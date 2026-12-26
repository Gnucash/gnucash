// SPDX-License-Identifier: GPL-2.0-or-later
#include "trep-sort.hpp"
#include <Account.h>
#include <Query.h>
#include <Split.h>
#include <Transaction.h>
#include <qof.h>
#if __has_include(<gnc-unicode.h>)
#include <gnc-unicode.h>
#endif
#include <algorithm>
#include <cmath>
#include <memory>
#include <stdexcept>
#include <string_view>

namespace gnc::report
{
namespace
{
// Keep the query paths in sync with sortkey-list in trep-engine.scm.
enum class Key { account, code, date, reconciled, status, reg, other, other_code,
                 amount, description, number, txn_number, memo, notes, none };
struct Field
{
    const char* name;
    Key key;
    const char* first;
    const char* second = nullptr;
};
constexpr Field fields[] = {
    {"account-name", Key::account, SPLIT_ACCT_FULLNAME},
    {"account-code", Key::code, SPLIT_ACCOUNT, ACCOUNT_CODE_},
    {"date", Key::date, SPLIT_TRANS, TRANS_DATE_POSTED},
    {"reconciled-date", Key::reconciled, SPLIT_DATE_RECONCILED},
    {"reconciled-status", Key::status, nullptr},
    {"register-order", Key::reg, QUERY_DEFAULT_SORT},
    {"corresponding-acc-name", Key::other, SPLIT_CORR_ACCT_NAME},
    {"corresponding-acc-code", Key::other_code, SPLIT_CORR_ACCT_CODE},
    {"amount", Key::amount, SPLIT_VALUE},
    {"description", Key::description, SPLIT_TRANS, TRANS_DESCRIPTION},
    {"number", Key::number, SPLIT_TRANS, TRANS_NUM},
    {"t-number", Key::txn_number, SPLIT_TRANS, TRANS_NUM},
    {"memo", Key::memo, SPLIT_MEMO},
    {"notes", Key::notes, nullptr},
    {"none", Key::none, nullptr}
};

const Field&
field (const SortKey& sort)
{
    for (const auto& f : fields)
        if (sort.key == f.name)
            return f;
    throw std::invalid_argument ("Unknown Transaction Report sort key: " + sort.key);
}

bool
custom (const Field& f, const SortKey& sort)
{
    return f.key == Key::status || f.key == Key::notes ||
           ((f.key == Key::date || f.key == Key::reconciled) && sort.interval != "none");
}

QofQueryParamList*
path (const Field& f, bool action)
{
    if (action && f.key == Key::number)
        return qof_query_build_param_list (SPLIT_ACTION, nullptr);
    return f.first ? qof_query_build_param_list (f.first, f.second, nullptr) : nullptr;
}

int
date_bucket (time64 t, const std::string& interval)
{
    // During custom sorting an ungrouped date has no comparator.
    if (interval == "none")
        return 0;
    if (interval == "weekly")
    {
        auto start = std::max (1, gnc_start_of_week ());
        return static_cast<int> (std::floor ((gnc_time64_get_day_start (t) / 86400.0 - 1 - start) / 7));
    }
    struct tm local {};
    if (!gnc_localtime_r (&t, &local))
        throw std::invalid_argument ("Invalid date for sorting");
    if (interval == "daily")
        return local.tm_year * 500 + local.tm_yday;
    if (interval == "monthly")
        return local.tm_year * 12 + local.tm_mon;
    if (interval == "quarterly")
        return local.tm_year * 4 + local.tm_mon / 3;
    return local.tm_year;
}

using Value = std::variant<int, gnc_numeric, std::string>;

Value
value (Split* s, Key key, const SortKey& sort, bool action)
{
    auto tx = xaccSplitGetParent (s);
    auto text = [](const char* str) { return std::string {str ? str : ""}; };
    switch (key)
    {
    case Key::account:
    case Key::other:
    {
        g_autofree char* name = key == Key::account ? gnc_account_get_full_name (xaccSplitGetAccount (s))
                                                    : xaccSplitGetCorrAccountFullName (s);
        return text (name);
    }
    case Key::code: return text (xaccAccountGetCode (xaccSplitGetAccount (s)));
    case Key::other_code: return text (xaccSplitGetCorrAccountCode (s));
    case Key::date: return date_bucket (xaccTransGetDate (tx), sort.interval);
    case Key::reconciled: return date_bucket (xaccSplitGetDateReconciled (s), sort.interval);
    case Key::amount: return xaccSplitGetValue (s);
    case Key::description: return text (xaccTransGetDescription (tx));
    case Key::number: return text (action ? xaccSplitGetAction (s) : xaccTransGetNum (tx));
    case Key::txn_number: return text (xaccTransGetNum (tx));
    case Key::memo: return text (xaccSplitGetMemo (s));
    case Key::notes: return text (xaccTransGetNotes (tx));
    case Key::status:
        // Scheme compares the length of the matching tail of reconcile-list.
        return static_cast<int> (std::string_view {"vfycn"}.find (xaccSplitGetReconcile (s)));
    default: return 0;
    }
}

bool
less (const Value& a, const Value& b)
{
    if (auto n = std::get_if<int> (&a))
        return *n < std::get<int> (b);
    if (auto amount = std::get_if<gnc_numeric> (&a))
        return gnc_numeric_compare (*amount, std::get<gnc_numeric> (b)) < 0;
    auto left = std::get<std::string> (a).c_str ();
    auto right = std::get<std::string> (b).c_str ();
#if __has_include(<gnc-unicode.h>)
    return gnc_unicode_compare_accented_case_sensitive (left, right) < 0;
#else
    return g_utf8_collate (left, right) < 0;
#endif
}

void
stable_sort_by (std::vector<Split*>& splits, Key key, const SortKey& sort, bool action)
{
    if (key == Key::none || key == Key::reg)
        return;
    // Compute each projection once, including allocated full account names.
    std::vector<std::pair<Split*, Value>> keyed;
    keyed.reserve (splits.size ());
    for (auto s : splits)
        keyed.emplace_back (s, value (s, key, sort, action));
    bool ascend = sort.order == "ascend";
    std::stable_sort (keyed.begin (), keyed.end (), [ascend](const auto& a, const auto& b) {
        return ascend ? less (a.second, b.second) : less (b.second, a.second);
    });
    std::transform (keyed.begin (), keyed.end (), splits.begin (), [](const auto& item) { return item.first; });
}
}

// The Scheme subtotal comparator uses posted dates even when the sort
// projection uses reconciled dates. Keep grouping separate from ordering.
std::optional<std::string>
group_value (Split* split, const SortKey& sort, bool action)
{
    auto key = field (sort).key;
    if (key == Key::date || key == Key::reconciled)
    {
        if (sort.interval == "none")
            return {};
        auto t = xaccTransGetDate (xaccSplitGetParent (split));
        GDate date {};
        gnc_gdate_set_time64 (&date, t);
        auto year = std::to_string (g_date_get_year (&date));
        if (sort.interval == "yearly")
            return year;
        if (sort.interval == "quarterly")
            return year + " Q" + std::to_string (1 + (g_date_get_month (&date) - 1) / 3);
        if (sort.interval == "weekly")
        {
            auto week = date_bucket (t, sort.interval);
            auto start = std::max (1, gnc_start_of_week ());
            gnc_gdate_set_time64 (&date, (7LL * week + 1 + start) * 86400 + 43200);
        }
        char label[32];
        g_date_strftime (label, sizeof label, sort.interval == "monthly" ? "%Y-%m" : "%Y-%m-%d", &date);
        return sort.interval == "weekly" ? std::string {"Week of "} + label : std::string {label};
    }
    if (!sort.subtotal || key == Key::amount || key == Key::reg || key == Key::none)
        return {};
    if (key == Key::status)
    {
        switch (xaccSplitGetReconcile (split))
        {
        case NREC: return "Unreconciled";
        case CREC: return "Cleared";
        case YREC: return "Reconciled";
        case FREC: return "Frozen";
        case VREC: return "Voided";
        default: return "Unknown";
        }
    }
    return std::get<std::string> (value (split, key, sort, action));
}

void
validate_sort (const TransactionSort& sort)
{
    for (auto key : {&sort.primary, &sort.secondary})
    {
        field (*key);
        if (key->order != "ascend" && key->order != "descend")
            throw std::invalid_argument ("Invalid sort order");
        auto& i = key->interval;
        if (i != "none" && i != "daily" && i != "weekly" && i != "monthly" && i != "quarterly" && i != "yearly")
            throw std::invalid_argument ("Invalid date grouping");
    }
}

std::vector<Split*>
sorted_splits (QofBook* book, const std::unordered_set<Account*>& accounts,
               const std::vector<Period>& dates, const TransactionSort& sort)
{
    std::unique_ptr<QofQuery, decltype (&qof_query_destroy)> query {qof_query_create_for (GNC_ID_SPLIT), qof_query_destroy};
    auto q = query.get ();
    qof_query_set_book (q, book);
    GList* list = nullptr;
    for (auto account : accounts)
        list = g_list_prepend (list, account);
    xaccQueryAddAccountMatch (q, list, QOF_GUID_MATCH_ANY, QOF_QUERY_AND);
    g_list_free (list);
    xaccQueryAddDateMatchTT (q, true, dates.front ().start, true, dates.back ().end, QOF_QUERY_AND);
    auto& primary = field (sort.primary);
    auto& secondary = field (sort.secondary);
    bool action = qof_book_use_split_action_for_num_field (book);
    bool manual = custom (primary, sort.primary) || custom (secondary, sort.secondary);
    if (!manual)
    {
        qof_query_set_sort_order (q, path (primary, action), path (secondary, action),
                                  qof_query_build_param_list (QUERY_DEFAULT_SORT, nullptr));
        qof_query_set_sort_increasing (q, sort.primary.order == "ascend", sort.secondary.order == "ascend", true);
    }
    std::vector<Split*> splits;
    for (auto node = qof_query_run (q); node; node = node->next)
        splits.push_back (static_cast<Split*> (node->data));
    if (manual)
    {
        stable_sort_by (splits, secondary.key, sort.secondary, action);
        stable_sort_by (splits, primary.key, sort.primary, action);
    }
    return splits;
}
}
