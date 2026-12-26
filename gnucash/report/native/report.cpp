// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <Account.hpp>
#include <Split.h>
#include <Transaction.h>
#include <gnc-commodity.h>
#include <qof.h>
#include <algorithm>
#include <map>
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

template<Statement kind>
void
statement (QofBook* book, const std::vector<Period>& dates, bool omit_zero, const Sink& emit)
{
    constexpr bool profit = kind == Statement::profit;
    constexpr bool balance = kind == Statement::balance;
    constexpr bool trial = kind == Statement::trial;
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
        std::string unit = gnc_commodity_get_unique_name (commodity);
        std::string group = section (type);
        auto values = balances (acc, dates, profit);
        if (omit_zero && std::all_of (values.begin (), values.end (), gnc_numeric_zero_p))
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
    for (const auto& [key, values] : totals)
    {
        Row row {key.first, "", key.second};
        row.insert (row.end (), values.begin (), values.end ());
        emit (row);
    }
}

void
journal (QofBook* book, const std::vector<Period>& dates, bool, const Sink& emit)
{
    emit ({"Date", "Description", "Account", "Memo", "Commodity", "Amount", "Currency", "Value"});
    std::vector<Split*> selected;
    auto list = accounts (book);
    for (auto node = list.get (); node; node = node->next)
    {
        auto acc = static_cast<Account*> (node->data);
        for (auto split : xaccAccountGetSplits (acc))
        {
            auto date = xaccTransGetDate (xaccSplitGetParent (split));
            if (date >= dates.front ().start && date <= dates.back ().end)
                selected.push_back (split);
        }
    }
    std::stable_sort (selected.begin (), selected.end (), [](Split* a, Split* b)
    {
        return xaccTransOrder (xaccSplitGetParent (a), xaccSplitGetParent (b)) < 0;
    });
    for (auto split : selected)
    {
        auto tx = xaccSplitGetParent (split);
        auto acc = xaccSplitGetAccount (split);
        char guid[GUID_ENCODING_LENGTH + 1];
        guid_to_string_buff (xaccTransGetGUID (tx), guid);
        auto unit = xaccAccountGetCommodity (acc);
        auto currency = xaccTransGetCurrency (tx);
        if (!unit || !currency)
            throw std::runtime_error ("Missing split commodity or transaction currency");
        emit ({iso_date (xaccTransGetDate (tx)), Link {xaccTransGetDescription (tx), guid, Link::Target::transaction},
               account_link (acc), xaccSplitGetMemo (split), gnc_commodity_get_unique_name (unit),
               checked (xaccSplitGetAmount (split)), gnc_commodity_get_unique_name (currency), checked (xaccSplitGetValue (split))});
    }
}
}

std::vector<Period>
periods (const Options& options)
{
    auto ends = options.ends;
    if (ends.empty ())
        ends.push_back (iso_date (gnc_time64_get_today_end ()));
    auto first = parse_date (options.start.empty () ? ends.front ().substr (0, 4) + "-01-01" : options.start);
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
