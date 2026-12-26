// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include "trep-sort.hpp"
#include <Account.hpp>
#include <Split.h>
#include <gncInvoice.h>
#include <gncOwner.h>
#include <gncEntry.h>
#include <tuple>
#include <Transaction.h>
#include <gnc-commodity.h>
#include <gnc-pricedb.h>
#include <qof.h>
#include <algorithm>
#include <map>
#include <unordered_set>
#include <memory>
#include <stdexcept>

namespace gnc::report
{
namespace
{
GDate
parse_date (const std::string& s)
{
    if (s.size () != 10 || s[4] != '-' || s[7] != '-' ||
        s.find_first_not_of ("0123456789-") != std::string::npos || std::count (s.begin (), s.end (), '-') != 2)
        throw std::invalid_argument ("Expected YYYY-MM-DD");
    auto y = std::stoi (s.substr (0, 4));
    auto m = static_cast<GDateMonth> (std::stoi (s.substr (5, 2)));
    auto d = std::stoi (s.substr (8));
    if (y < 1400 || !g_date_valid_dmy (d, m, y))
        throw std::invalid_argument ("Invalid report date " + s);
    GDate date {};
    g_date_set_dmy (&date, d, m, y);
    return date;
}

std::string
iso_date (time64 t)
{
    auto date = time64_to_gdate (t);
    char buf[11];
    g_date_strftime (buf, sizeof buf, "%Y-%m-%d", &date);
    return buf;
}

// Use the same calendar operations as the accounting period selector.
// Resolve every boundary against one local day, even across midnight.
std::string
resolve_date (const std::string& value, time64 today)
{
    if (value.compare (0, 9, "relative:") != 0)
        return value;
    static const std::map<std::string, void (*) (GDate*)> boundaries {
        {"start-this-month", gnc_gdate_set_month_start}, {"end-this-month", gnc_gdate_set_month_end},
        {"start-prev-month", gnc_gdate_set_prev_month_start}, {"end-prev-month", gnc_gdate_set_prev_month_end},
        {"start-current-quarter", gnc_gdate_set_quarter_start}, {"end-current-quarter", gnc_gdate_set_quarter_end},
        {"start-prev-quarter", gnc_gdate_set_prev_quarter_start}, {"end-prev-quarter", gnc_gdate_set_prev_quarter_end},
        {"start-cal-year", gnc_gdate_set_year_start}, {"end-cal-year", gnc_gdate_set_year_end},
        {"start-prev-year", gnc_gdate_set_prev_year_start}, {"end-prev-year", gnc_gdate_set_prev_year_end}};
    if (value == "relative:today")
        return iso_date (today);
    auto boundary = boundaries.find (value.substr (9));
    if (boundary == boundaries.end ())
        throw std::invalid_argument ("Unsupported relative date " + value);
    auto date = time64_to_gdate (today);
    boundary->second (&date);
    return iso_date (gnc_time64_get_day_start_gdate (&date));
}

gnc_numeric
checked (gnc_numeric n)
{
    if (gnc_numeric_check (n))
        throw std::overflow_error ("Invalid or overflowing report amount");
    return n;
}

gnc_numeric
add (gnc_numeric a, gnc_numeric b)
{
    return checked (gnc_numeric_add (a, b, GNC_DENOM_AUTO, GNC_HOW_DENOM_REDUCE | GNC_HOW_RND_NEVER));
}

Link
account_link (Account* acc)
{
    std::unique_ptr<char, decltype (&g_free)> name {gnc_account_get_full_name (acc), g_free};
    char guid[GUID_ENCODING_LENGTH + 1];
    guid_to_string_buff (xaccAccountGetGUID (acc), guid);
    return {name.get (), guid, Link::Target::account};
}

using Accounts = std::unique_ptr<GList, decltype (&g_list_free)>;
Accounts
accounts (QofBook* book)
{
    return {gnc_account_get_descendants_sorted (gnc_book_get_root_account (book)), g_list_free};
}

enum class Statement { summary, balance, profit, trial };

const char*
section (GNCAccountType type)
{
    switch (type)
    {
    case ACCT_TYPE_CREDIT:
    case ACCT_TYPE_CREDITLINE:
    case ACCT_TYPE_PAYABLE:
    case ACCT_TYPE_LIABILITY: return "Liabilities";
    case ACCT_TYPE_EQUITY: return "Equity";
    case ACCT_TYPE_INCOME: return "Income";
    case ACCT_TYPE_EXPENSE: return "Expenses";
    case ACCT_TYPE_TRADING: return "Trading";
    default: return "Assets";
    }
}

using Amounts = std::vector<gnc_numeric>;

// Accumulated balances already include all earlier splits. Only read the
// last split at each boundary. Never sum the running balances themselves.
Amounts
balances (Account* acc, const std::vector<Period>& dates, bool profit)
{
    const auto& splits = xaccAccountGetSplits (acc);
    auto next = splits.begin ();
    auto at = [&](time64 end)
    {
        next = std::upper_bound (next, splits.end (), end, [](time64 date, const Split* s)
        {
            return date < xaccTransGetDate (xaccSplitGetParent (s));
        });
        if (next == splits.begin ())
            return gnc_numeric_zero ();
        auto s = *std::prev (next);
        return checked (profit ? xaccSplitGetNoclosingBalance (s) : xaccSplitGetBalance (s));
    };
    auto prior = profit ? at (dates.front ().start - 1) : gnc_numeric_zero ();
    Amounts result;
    result.reserve (dates.size ());
    for (const auto& period : dates)
    {
        auto current = at (period.end);
        result.push_back (profit ? checked (gnc_numeric_sub (current, prior, GNC_DENOM_AUTO,
                                                            GNC_HOW_DENOM_REDUCE | GNC_HOW_RND_NEVER)) : current);
        prior = current;
    }
    return result;
}

// Rates are valid only for this render, target currency and price policy.
// Cache the rate, never a rounded result for a particular account.
class Valuation
{
    GNCPriceDB* db;
    gnc_commodity* target = nullptr;
    const Options& options;
    const std::vector<Period>& dates;
    std::map<const gnc_commodity*, Amounts> rates;

public:
    Valuation (QofBook* book, const Options& opts, const std::vector<Period>& periods)
        : db (gnc_pricedb_get_db (book)), options (opts), dates (periods)
    {
        if (opts.currency.empty ())
            return;
        target = gnc_commodity_table_lookup (gnc_commodity_table_get_table (book), GNC_COMMODITY_NS_CURRENCY,
                                             opts.currency.c_str ());
        if (!target)
            throw std::invalid_argument ("Unknown report currency: " + opts.currency);
    }

    const char* unit (const gnc_commodity* source) const
    {
        return gnc_commodity_get_unique_name (target ? target : source);
    }

    gnc_numeric convert (gnc_numeric value, const gnc_commodity* source, size_t column)
    {
        if (!target || gnc_numeric_zero_p (value) || gnc_commodity_equiv (target, source))
            return value;
        auto& prices = rates.try_emplace (source, dates.size (), gnc_numeric_zero ()).first->second;
        auto& rate = prices[options.price_source == "latest" ? 0 : column];
        if (gnc_numeric_zero_p (rate))
        {
            auto end = dates[column].end;
            if (options.price_source == "latest")
                rate = gnc_pricedb_get_latest_price (db, source, target);
            else if (options.price_source == "nearest")
                rate = gnc_pricedb_get_nearest_price (db, source, target, end);
            else
                rate = gnc_pricedb_get_nearest_before_price (db, source, target, end);
            if (!gnc_numeric_positive_p (checked (rate)))
                throw std::runtime_error ("No usable " + options.price_source + " price for " +
                                          gnc_commodity_get_unique_name (source) + " in " + options.currency +
                                          " for " + dates[column].label);
        }
        return checked (gnc_numeric_mul (value, rate, GNC_DENOM_AUTO, GNC_HOW_DENOM_REDUCE | GNC_HOW_RND_NEVER));
    }

    void convert (Amounts& values, const gnc_commodity* source)
    {
        if (target)
            for (size_t i = 0; i < values.size (); ++i)
                values[i] = convert (values[i], source, i);
    }
};

// Collect changes to the difference between holdings and their transaction
// values. Group before conversion so cancelling amounts need no quote.
class Revaluation
{
    const std::vector<Period>& dates;
    std::map<const gnc_commodity*, Amounts> changes;

    void record (const gnc_commodity* unit, size_t index, gnc_numeric amount)
    {
        if (!unit)
            throw std::runtime_error ("Missing currency in balance sheet transaction");
        auto& delta = changes.try_emplace (unit, dates.size (), gnc_numeric_zero ()).first->second;
        delta[index] = add (delta[index], amount);
    }

public:
    explicit Revaluation (const std::vector<Period>& periods) : dates (periods) {}

    void collect (Account* account)
    {
        auto unit = xaccAccountGetCommodity (account);
        size_t column = 0;
        for (auto split : xaccAccountGetSplits (account))
        {
            auto tx = xaccSplitGetParent (split);
            auto posted = xaccTransGetDate (tx);
            while (column < dates.size () && posted > dates[column].end)
                ++column;
            if (column == dates.size ())
                break;
            auto currency = xaccTransGetCurrency (tx);
            auto amount = checked (xaccSplitGetAmount (split));
            auto value = checked (xaccSplitGetValue (split));
            if (unit == currency && gnc_numeric_equal (amount, value))
                continue;
            record (unit, column, amount);
            record (currency, column, checked (gnc_numeric_neg (value)));
        }
    }

    Amounts gains (Valuation& valuation) const
    {
        Amounts result (dates.size (), gnc_numeric_zero ());
        for (const auto& [unit, delta] : changes)
        {
            auto balance = gnc_numeric_zero ();
            for (size_t i = 0; i < dates.size (); ++i)
            {
                balance = add (balance, delta[i]);
                result[i] = add (result[i], valuation.convert (balance, unit, i));
            }
        }
        return result;
    }
};

template<Statement kind>
void
statement (QofBook* book, const std::vector<Period>& dates, const Options& options, const Sink& emit)
{
    Valuation valuation (book, options, dates);
    Revaluation revaluation (dates);
    constexpr bool profit = kind == Statement::profit;
    constexpr bool balance = kind == Statement::balance;
    constexpr bool trial = kind == Statement::trial;
    bool trading = balance && qof_book_use_trading_accounts (book);
    bool show_gains = balance && !trading && !options.currency.empty ();
    Row header {"Section", "Account", "Commodity"};
    for (const auto& period : dates)
    {
        if (trial)
        {
            header.emplace_back (period.label + " Debit");
            header.emplace_back (period.label + " Credit");
        }
        else
            header.emplace_back (profit ? iso_date (period.start) + " to " + period.label : period.label);
    }
    emit (header);
    std::map<std::pair<std::string, std::string>, Amounts> totals;
    auto accumulate = [&](const std::string& label, const std::string& unit, const Amounts& amounts, bool negate)
    {
        auto& values = totals.try_emplace ({label, unit}, amounts.size (), gnc_numeric_zero ()).first->second;
        for (size_t i = 0; i < amounts.size (); ++i)
            values[i] = add (values[i], negate ? checked (gnc_numeric_neg (amounts[i])) : amounts[i]);
    };
    auto list = accounts (book);
    for (auto node = list.get (); node; node = node->next)
    {
        auto acc = static_cast<Account*> (node->data);
        auto type = xaccAccountGetType (acc);
        auto commodity = xaccAccountGetCommodity (acc);
        bool flow = type == ACCT_TYPE_INCOME || type == ACCT_TYPE_EXPENSE;
        if ((profit && !flow) || !commodity)
            continue;
        std::string unit = valuation.unit (commodity);
        std::string group = section (type);
        if (balance && group == "Trading")
        {
            if (!trading)
                continue;
            group = "Equity";
        }
        if (show_gains && (group == "Assets" || group == "Liabilities"))
            revaluation.collect (acc);
        auto values = balances (acc, dates, profit);
        valuation.convert (values, commodity);
        if (options.omit_zero && std::all_of (values.begin (), values.end (), gnc_numeric_zero_p))
            continue;
        if (balance && flow)
        {
            accumulate ("Unclosed earnings", unit, values, true);
            continue;
        }
        Row row {group, account_link (acc), unit};
        if (trial)
        {
            Amounts columns;
            for (auto n : values)
            {
                bool credit = gnc_numeric_negative_p (n);
                columns.push_back (credit ? gnc_numeric_zero () : n);
                columns.push_back (credit ? checked (gnc_numeric_neg (n)) : gnc_numeric_zero ());
            }
            values = std::move (columns);
        }
        if (profit)
            accumulate ("Net income", unit, values, true);
        if ((profit && type == ACCT_TYPE_INCOME) || (balance && (group == "Liabilities" || group == "Equity")))
            for (auto& value : values)
                value = checked (gnc_numeric_neg (value));
        if (kind != Statement::summary)
            accumulate (trial ? "Total" : "Total " + group, unit, values, false);
        row.insert (row.end (), values.begin (), values.end ());
        emit (row);
    }
    if (show_gains)
    {
        auto gains = revaluation.gains (valuation);
        if (!options.omit_zero || !std::all_of (gains.begin (), gains.end (), gnc_numeric_zero_p))
            accumulate ("Unrealized gains", valuation.unit (nullptr), gains, false);
    }
    for (const auto& [key, values] : totals)
    {
        Row row {key.first, "", key.second};
        row.insert (row.end (), values.begin (), values.end ());
        emit (row);
    }
}

template<bool profit>
void
series (QofBook* book, const std::vector<Period>& dates, const Options& options, const Sink& emit)
{
    Valuation valuation (book, options, dates);
    Row header {"Commodity", "Series"};
    for (const auto& period : dates)
        header.emplace_back (profit ? iso_date (period.start) + " to " + period.label : period.label);
    emit (header);
    using Pair = std::pair<Amounts, Amounts>;
    std::map<std::string, Pair> groups;
    auto list = accounts (book);
    for (auto node = list.get (); node; node = node->next)
    {
        auto acc = static_cast<Account*> (node->data);
        std::string group = section (xaccAccountGetType (acc));
        bool first = group == (profit ? "Income" : "Assets");
        if (!first && group != (profit ? "Expenses" : "Liabilities"))
            continue;
        auto unit = xaccAccountGetCommodity (acc);
        if (!unit)
            continue;
        auto& pair = groups[valuation.unit (unit)];
        auto& values = first ? pair.first : pair.second;
        values.resize (dates.size (), gnc_numeric_zero ());
        auto current = balances (acc, dates, profit);
        valuation.convert (current, unit);
        for (size_t i = 0; i < current.size (); ++i)
            values[i] = add (values[i], first == profit ? checked (gnc_numeric_neg (current[i])) : current[i]);
    }
    for (auto& [unit, pair] : groups)
    {
        auto& [left, right] = pair;
        left.resize (dates.size (), gnc_numeric_zero ());
        right.resize (dates.size (), gnc_numeric_zero ());
        auto write = [&](const char* label, const Amounts& values)
        {
            Row row {unit, label};
            row.insert (row.end (), values.begin (), values.end ());
            emit (row);
        };
        write (profit ? "Income" : "Assets", left);
        write (profit ? "Expenses" : "Liabilities", right);
        for (size_t i = 0; i < left.size (); ++i)
            left[i] = add (left[i], checked (gnc_numeric_neg (right[i])));
        write (profit ? "Net income" : "Net worth", left);
    }
}

Link
transaction_link (Transaction* tx)
{
    char guid[GUID_ENCODING_LENGTH + 1];
    guid_to_string_buff (xaccTransGetGUID (tx), guid);
    auto description = xaccTransGetDescription (tx);
    return {description ? description : "", guid, Link::Target::transaction};
}

auto
split_range (Account* account, const std::vector<Period>& dates)
{
    const auto& splits = xaccAccountGetSplits (account);
    auto first = std::lower_bound (splits.begin (), splits.end (), dates.front ().start, [](auto s, time64 date)
    {
        return xaccTransGetDate (xaccSplitGetParent (s)) < date;
    });
    auto last = std::upper_bound (first, splits.end (), dates.back ().end, [](time64 date, auto s)
    {
        return date < xaccTransGetDate (xaccSplitGetParent (s));
    });
    return std::make_pair (first, last);
}

// Allocate the single side of a one-to-many transaction only when the
// counterpart values exactly explain the source in the same currency.
// Never infer allocations between several debits and several credits.
bool
can_allocate (Split* source, Transaction* tx)
{
    if (!gnc_commodity_equiv (xaccAccountGetCommodity (xaccSplitGetAccount (source)), xaccTransGetCurrency (tx)))
        return false;
    auto value = checked (xaccSplitGetValue (source));
    if (gnc_numeric_zero_p (value) || !gnc_numeric_equal (value, xaccSplitGetAmount (source)))
        return false;
    auto sum = value;
    for (auto node = xaccTransGetSplitList (tx); node; node = node->next)
    {
        auto other = static_cast<Split*> (node->data);
        if (other == source)
            continue;
        auto n = checked (xaccSplitGetValue (other));
        if (gnc_numeric_zero_p (n) || gnc_numeric_negative_p (n) == gnc_numeric_negative_p (value))
            return false;
        sum = add (sum, n);
    }
    return gnc_numeric_zero_p (sum);
}

// Resolve saved choice strings once per report, outside the split loop.
struct SplitFilter
{
    char reconcile {};
    std::optional<bool> voided;
    std::optional<bool> closing;

    explicit SplitFilter (const std::optional<TransactionFilters>& filters)
    {
        if (!filters)
            return;
        if (filters->reconcile == "unreconciled")
            reconcile = NREC;
        else if (filters->reconcile == "cleared")
            reconcile = CREC;
        else if (filters->reconcile == "reconciled")
            reconcile = YREC;
        else if (filters->reconcile != "all")
            throw std::invalid_argument ("Invalid Reconciled Status");
        if (filters->voids == "non-void-only" || filters->voids == "void-only")
            voided = filters->voids == "void-only";
        else if (filters->voids != "both")
            throw std::invalid_argument ("Invalid Void Transactions");
        if (filters->closing == "exclude-closing" || filters->closing == "closing-only")
            closing = filters->closing == "closing-only";
        else if (filters->closing != "include-both")
            throw std::invalid_argument ("Invalid Closing transactions");
    }

    bool matches (char state, const Transaction* tx) const
    {
        return (!reconcile || state == reconcile) &&
               (!voided || *voided == (state == VREC)) &&
               (!closing || *closing == bool (xaccTransGetIsClosingTxn (tx)));
    }
};

struct Subtotal
{
    std::optional<std::string> label;
    std::map<std::string, gnc_numeric> amounts;

    void accumulate (const char* unit, gnc_numeric amount)
    {
        auto& sum = amounts.try_emplace (unit, gnc_numeric_zero ()).first->second;
        sum = add (sum, amount);
    }

    void finish (const Sink& emit)
    {
        for (const auto& [unit, sum] : amounts)
            emit ({"", "", label ? "Total For " + *label : "Net change", "", "", "", unit, sum});
        amounts.clear ();
    }
};

enum class Detail { ledger, account_register, transactions };

template<Detail kind>
void
detail (QofBook* book, const std::vector<Period>& dates, const Options& options, const Sink& emit)
{
    constexpr bool allocate = kind == Detail::transactions;
    constexpr bool ledger = kind == Detail::ledger;
    const auto& filters = options.transaction_filters;
    const SplitFilter filter {filters};
    std::unordered_set<Account*> selected;
    for (const auto& id : options.account_guids)
    {
        GncGUID guid {};
        auto account = string_to_guid (id.c_str (), &guid) ? xaccAccountLookup (&guid, book) : nullptr;
        if (!account || account == gnc_book_get_root_account (book))
            throw std::invalid_argument ("Account missing from this book: " + id);
        selected.insert (account);
    }
    Row header {"Account", "Date", "Description", "Other account", "Memo", "Reconcile", "Commodity"};
    if (ledger)
        header.insert (header.end (), {"Debit", "Credit"});
    else
        header.emplace_back ("Amount");
    if (!allocate)
        header.emplace_back ("Balance");
    emit (header);
    const auto& sort = options.transaction_sort;
    const bool action = sort && qof_book_use_split_action_for_num_field (book);
    Subtotal primary, secondary, grand;
    Account* current = nullptr;
    Link link {};
    const char* name = nullptr;
    auto total = gnc_numeric_zero ();
    auto finish_account = [&] {
        if (allocate && !sort && current)
            emit ({link, "", "Net change", "", "", "", name, total});
    };
    auto visit = [&](Split* split)
    {
        auto tx = xaccSplitGetParent (split);
        auto state = xaccSplitGetReconcile (split);
        if (filters && !filter.matches (state, tx))
            return;
        auto account = xaccSplitGetAccount (split);
        if (account != current)
        {
            finish_account ();
            auto unit = xaccAccountGetCommodity (account);
            if (!unit)
                throw std::runtime_error ("Missing account commodity");
            current = account;
            link = account_link (account);
            name = gnc_commodity_get_unique_name (unit);
            total = gnc_numeric_zero ();
        }
        auto amount = checked (filters && state == VREC ? xaccSplitVoidFormerAmount (split)
                                                       : xaccSplitGetAmount (split));
        if (sort)
        {
            auto first = group_value (split, sort->primary, action);
            auto second = group_value (split, sort->secondary, action);
            // A primary boundary also closes the inner group, even when
            // the next account has the same first month or description.
            if (first != primary.label || second != secondary.label)
            {
                secondary.finish (emit);
                secondary.label = std::move (second);
            }
            if (first != primary.label)
            {
                primary.finish (emit);
                primary.label = std::move (first);
            }
            if (primary.label)
                primary.accumulate (name, amount);
            if (secondary.label)
                secondary.accumulate (name, amount);
            if (sort->grand_total)
                grand.accumulate (name, amount);
        }
        else if (allocate)
            total = add (total, amount);
        auto write = [&](Split* other, gnc_numeric value)
        {
            auto memo = xaccSplitGetMemo (split);
            Row row {link, iso_date (xaccTransGetDate (tx)), transaction_link (tx),
                     other ? Cell {account_link (xaccSplitGetAccount (other))} : Cell {"Split Transaction"},
                     memo ? memo : "", std::string (1, state), name};
            if (ledger)
            {
                bool credit = gnc_numeric_negative_p (value);
                row.emplace_back (credit ? gnc_numeric_zero () : value);
                row.emplace_back (credit ? checked (gnc_numeric_neg (value)) : gnc_numeric_zero ());
            }
            else
                row.emplace_back (value);
            if (!allocate)
                row.emplace_back (checked (xaccSplitGetBalance (split)));
            emit (row);
        };
        auto other = xaccSplitGetOtherSplit (split);
        if (!allocate || filters || other || !can_allocate (split, tx))
            write (other, amount);
        else
            for (auto item = xaccTransGetSplitList (tx); item; item = item->next)
            {
                auto counterpart = static_cast<Split*> (item->data);
                if (counterpart != split)
                    write (counterpart, checked (gnc_numeric_neg (xaccSplitGetValue (counterpart))));
            }
    };

    if (sort)
    {
        for (auto split : sorted_splits (book, selected, dates, *sort))
            visit (split);
    }
    else
    {
        auto list = accounts (book);
        for (auto node = list.get (); node; node = node->next)
        {
            auto account = static_cast<Account*> (node->data);
            if (!selected.empty () && !selected.count (account))
                continue;
            auto [first, last] = split_range (account, dates);
            std::for_each (first, last, visit);
        }
    }
    finish_account ();
    secondary.finish (emit);
    primary.finish (emit);
    grand.finish (emit);
}

// Reconstruct each lot at the cutoff. Today's paid flag would suppress
// invoices paid after a historical reporting date.
template<GNCAccountType type>
void
aging (QofBook* book, const std::vector<Period>& dates, const Options& options, const Sink& emit)
{
    if (dates.size () != 1)
        throw std::invalid_argument ("Aging requires one as-of date");
    auto cutoff = dates.back ().end;
    auto as_of = time64_to_gdate (cutoff);
    emit ({"Owner", "Owner ID", "Account", "Commodity", "Current", "1-30", "31-60", "61-90", "91+", "Unallocated", dates.back ().label});
    auto list = accounts (book);
    for (auto node = list.get (); node; node = node->next)
    {
        auto account = static_cast<Account*> (node->data);
        if (xaccAccountGetType (account) != type)
            continue;
        std::map<GNCLot*, gnc_numeric> lots;
        for (auto split : xaccAccountGetSplits (account))
        {
            if (xaccTransGetDate (xaccSplitGetParent (split)) > cutoff)
                break;
            auto it = lots.try_emplace (xaccSplitGetLot (split), gnc_numeric_zero ()).first;
            it->second = add (it->second, checked (xaccSplitGetAmount (split)));
        }
        using Key = std::tuple<std::string, std::string, std::string>;
        std::map<Key, Amounts> owners;
        for (const auto& [lot, amount] : lots)
        {
            if (gnc_numeric_zero_p (amount))
                continue;
            auto invoice = lot ? gncInvoiceGetInvoiceFromLot (lot) : nullptr;
            GncOwner payment {};
            auto owner = invoice ? gncInvoiceGetOwner (invoice) :
                         (lot && gncOwnerGetOwnerFromLot (lot, &payment) ? &payment : nullptr);
            owner = owner ? gncOwnerGetEndOwner (owner) : nullptr;
            char guid[GUID_ENCODING_LENGTH + 1] {};
            if (owner)
                guid_to_string_buff (gncOwnerGetGUID (owner), guid);
            auto name = owner ? gncOwnerGetName (owner) : nullptr;
            auto id = owner ? gncOwnerGetID (owner) : nullptr;
            Key key {name ? name : "Unassigned", id ? id : "", guid};
            auto& buckets = owners.try_emplace (key, 7, gnc_numeric_zero ()).first->second;
            int bucket = 5;
            if (invoice && gncInvoiceGetDatePosted (invoice) <= cutoff)
            {
                auto due = time64_to_gdate (gncInvoiceGetDateDue (invoice));
                auto days = g_date_days_between (&due, &as_of);
                bucket = days <= 0 ? 0 : std::min (4, 1 + (days - 1) / 30);
            }
            auto value = type == ACCT_TYPE_PAYABLE ? checked (gnc_numeric_neg (amount)) : amount;
            buckets[bucket] = add (buckets[bucket], value);
            buckets.back () = add (buckets.back (), value);
        }
        for (const auto& [key, buckets] : owners)
        {
            if (options.omit_zero && gnc_numeric_zero_p (buckets.back ()))
                continue;
            auto commodity = xaccAccountGetCommodity (account);
            if (!commodity)
                throw std::runtime_error ("Missing business account commodity");
            Row row {std::get<0> (key), std::get<1> (key), account_link (account), gnc_commodity_get_unique_name (commodity)};
            row.insert (row.end (), buckets.begin (), buckets.end ());
            emit (row);
        }
    }
}

void
invoice_lines (QofBook* book, const std::vector<Period>& dates, const Options&, const Sink& emit)
{
    emit ({"Posted", "Due", "Type", "ID", "Owner", "Description", "Quantity", "Currency", "Net", "Tax", "Total"});
    auto list = accounts (book);
    std::vector<GncInvoice*> documents;
    for (auto node = list.get (); node; node = node->next)
    {
        auto acc = static_cast<Account*> (node->data);
        auto type = xaccAccountGetType (acc);
        if (type != ACCT_TYPE_RECEIVABLE && type != ACCT_TYPE_PAYABLE)
            continue;
        auto [first, last] = split_range (acc, dates);
        for (; first != last; ++first)
        {
            auto tx = xaccSplitGetParent (*first);
            auto invoice = gncInvoiceGetInvoiceFromTxn (tx);
            if (invoice && gncInvoiceGetPostedTxn (invoice) == tx)
                documents.push_back (invoice);
        }
    }
    std::sort (documents.begin (), documents.end (), [](auto a, auto b)
    {
        return xaccTransOrder (gncInvoiceGetPostedTxn (a), gncInvoiceGetPostedTxn (b)) < 0;
    });
    documents.erase (std::unique (documents.begin (), documents.end ()), documents.end ());
    for (auto invoice : documents)
    {
        bool customer = gncInvoiceGetOwnerType (invoice) == GNC_OWNER_CUSTOMER;
        bool credit = gncInvoiceGetIsCreditNote (invoice);
        auto currency = gncInvoiceGetCurrency (invoice);
        if (!currency)
            throw std::runtime_error ("Missing document currency");
        auto id = transaction_link (gncInvoiceGetPostedTxn (invoice));
        id.text = gncInvoiceGetID (invoice);
        for (auto node = gncInvoiceGetEntries (invoice); node; node = node->next)
        {
            auto entry = static_cast<GncEntry*> (node->data);
            auto net = checked (gncEntryGetDocValue (entry, true, customer, credit));
            auto tax = checked (gncEntryGetDocTaxValue (entry, true, customer, credit));
            emit ({iso_date (gncInvoiceGetDatePosted (invoice)), iso_date (gncInvoiceGetDateDue (invoice)),
                   gncInvoiceGetTypeString (invoice), id, gncOwnerGetName (gncInvoiceGetOwner (invoice)),
                   gncEntryGetDescription (entry), checked (gncEntryGetDocQuantity (entry, credit)),
                   gnc_commodity_get_unique_name (currency), net, tax, add (net, tax)});
        }
    }
}

void
journal (QofBook* book, const std::vector<Period>& dates, const Options&, const Sink& emit)
{
    emit ({"Date", "Description", "Account", "Memo", "Commodity", "Amount", "Currency", "Value"});
    std::vector<Split*> selected;
    auto list = accounts (book);
    for (auto node = list.get (); node; node = node->next)
    {
        auto acc = static_cast<Account*> (node->data);
        auto [first, last] = split_range (acc, dates);
        selected.insert (selected.end (), first, last);
    }
    std::stable_sort (selected.begin (), selected.end (), [](Split* a, Split* b)
    {
        return xaccTransOrder (xaccSplitGetParent (a), xaccSplitGetParent (b)) < 0;
    });
    for (auto split : selected)
    {
        auto tx = xaccSplitGetParent (split);
        auto acc = xaccSplitGetAccount (split);
        auto memo = xaccSplitGetMemo (split);
        auto unit = xaccAccountGetCommodity (acc);
        auto currency = xaccTransGetCurrency (tx);
        if (!unit || !currency)
            throw std::runtime_error ("Missing split commodity or transaction currency");
        emit ({iso_date (xaccTransGetDate (tx)), transaction_link (tx),
               account_link (acc), memo ? memo : "", gnc_commodity_get_unique_name (unit),
               checked (xaccSplitGetAmount (split)), gnc_commodity_get_unique_name (currency), checked (xaccSplitGetValue (split))});
    }
}
}

std::vector<Period>
periods (const Options& options, time64 today)
{
    if (options.transaction_sort)
    {
        if (!options.transaction_filters)
            throw std::invalid_argument ("Transaction sorting requires transaction filters");
        validate_sort (*options.transaction_sort);
    }
    if (const auto& f = options.transaction_filters)
    {
        if (lookup (options.report).generate != detail<Detail::transactions> || options.account_guids.empty ())
            throw std::invalid_argument ("Transaction filters require a Transaction Report with selected accounts");
        (void)SplitFilter {f};
    }
    if (!options.account_guids.empty ())
    {
        const auto& def = lookup (options.report);
        if (def.generate != detail<Detail::transactions> && def.generate != detail<Detail::ledger> &&
            def.generate != detail<Detail::account_register>)
            throw std::invalid_argument ("Account selection requires a detail report");
        std::unordered_set<std::string> seen;
        for (const auto& id : options.account_guids)
            if (id.size () != GUID_ENCODING_LENGTH || id.find_first_not_of ("0123456789abcdef") != std::string::npos ||
                !seen.insert (id).second)
                throw std::invalid_argument ("Invalid or duplicate account GUID");
    }
    if (options.title.find ('\0') != std::string::npos)
        throw std::invalid_argument ("Invalid report title");
    if (options.stylesheet != "plain" && options.stylesheet != "compact" && options.stylesheet != "ledger")
        throw std::invalid_argument ("Expected stylesheet plain, compact or ledger");
    if (options.price_source != "before" && options.price_source != "nearest" && options.price_source != "latest")
        throw std::invalid_argument ("Expected price source before, nearest or latest");
    if (options.currency.empty () && options.price_source != "before")
        throw std::invalid_argument ("A price source requires a report currency");
    if (!options.currency.empty ())
    {
        const auto& def = lookup (options.report);
        if (def.generate != statement<Statement::summary> && def.generate != statement<Statement::balance> &&
            def.generate != statement<Statement::profit> && def.generate != statement<Statement::trial> && def.chart == Chart::none)
            throw std::invalid_argument ("This report requires original commodities");
        if (options.currency.find_first_not_of ("ABCDEFGHIJKLMNOPQRSTUVWXYZ") != std::string::npos)
            throw std::invalid_argument ("Use an uppercase currency mnemonic");
    }
    auto ends = options.ends;
    if (ends.empty ())
        ends.push_back (iso_date (today));
    for (auto& date : ends)
        date = resolve_date (date, today);
    auto first = parse_date (options.start.empty () ? ends.front ().substr (0, 4) + "-01-01" : resolve_date (options.start, today));
    auto start = gnc_time64_get_day_start_gdate (&first);
    std::vector<Period> dates;
    for (const auto& label : ends)
    {
        auto date = parse_date (label);
        auto end = gnc_time64_get_day_end_gdate (&date);
        if (end < start)
            throw std::invalid_argument ("Report dates must be ordered and distinct");
        dates.push_back ({label, start, end});
        start = end + 1;
    }
    return dates;
}

const std::vector<Definition>&
registry ()
{
    static const std::vector<Definition> reports {
        {"summary", "3298541c236b494998b236dfad6ad752", "Account Summary", statement<Statement::summary>},
        {"balance-sheet", "065d5d5a77ba11e8b31e83ada73c5eea", "Balance Sheet (Multicolumn)", statement<Statement::balance>},
        {"pnl", "0e94fd0277ba11e8825d43e27232c9d4", "Income Statement (Multicolumn)", statement<Statement::profit>},
        {"trial-balance", "216cd0cf6931453ebcce85415aba7082", "Trial Balance", statement<Statement::trial>},
        {"transactions", "2fe3b9833af044abb929a88d5a59620f", "Transaction Report", detail<Detail::transactions>},
        {"register", "22104e02654c4adba844ee75a3f8d173", "Register", detail<Detail::account_register>},
        {"ledger", "2e22929e5c5b4b769f615a815ef0c20f", "General Ledger", detail<Detail::ledger>},
        {"receivables", "9cf76bed17f14401b8e3e22d0079cb98", "Receivable Aging", aging<ACCT_TYPE_RECEIVABLE>},
        {"payables", "e57770f2dbca46619d6dac4ac5469b50", "Payable Aging", aging<ACCT_TYPE_PAYABLE>},
        {"invoice-lines", "517b165855154db1a01c11e941f42fe2", "Posted Invoice and Bill Lines", invoice_lines},
        {"net-worth", "cbba1696c8c24744848062c7f1cf4a72", "Net Worth by Commodity", series<false>, Chart::bar},
        {"net-worth-line", "d8b63264186b11e19038001558291366", "Net Worth by Commodity (Line Chart)", series<false>, Chart::line},
        {"income-expense", "80769921e87943adade887b9835a7685", "Income and Expenses", series<true>, Chart::bar},
        {"journal", "25455562bd234dd0b048ecc5a8af9e43", "General Journal", journal}
    };
    return reports;
}

const Definition&
lookup (const std::string& name)
{
    for (const auto& report : registry ())
        if (name == report.name || name == report.guid)
            return report;
    throw std::invalid_argument ("Unknown native report: " + name);
}
}
