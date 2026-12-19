// SPDX-License-Identifier: GPL-2.0-or-later
// Book adapter checks which need no data file.
#include <gtest/gtest.h>

#include <algorithm>

#include "book.hpp"
#include "qof.h"

using namespace gnc::shell;
using namespace gnc::shell::book;
using Strings = std::vector<std::string>;

namespace
{
bool all (const std::string&) { return true; }
Commands account () { return commands (Kind::account, "", {}, true, true, "all", all); }
Commands at_book () { return commands (Kind::book, "", {}, false, true, "", all); }
std::string parse (const std::string& s) { return parse_command (account (), s).repr; }
std::string book_parse (const std::string& s) { return parse_command (at_book (), s).repr; }

Column column (Kind kind, const std::string& title, bool grid = false)
{
    for (const auto& c : columns_for (kind, grid))
        if (c.title == title)
            return c;
    throw std::runtime_error{"no column " + title};
}
bool has_column (const std::vector<Column>& cols, const std::string& title)
{
    for (const auto& c : cols)
        if (c.title == title)
            return true;
    return false;
}

time64 day (int d, int m, int y) { return gnc_dmy2time64 (d, m, y); }

DateSpec spec (DateSpec::Type type, int n = 1)
{
    DateSpec s;
    s.type = type;
    s.n = n;
    return s;
}
DateSpec month (int y, int m)
{
    auto s = spec (DateSpec::Type::month);
    s.y = y;
    s.m = m;
    return s;
}
const Activity no_activity = []() -> const std::vector<time64>&
{
    static const std::vector<time64> empty;
    return empty;
};
std::string range (const DateWindowRef& w) { return shell_range (w->period); }

std::string resolve (const std::string& input)
{
    const auto entries = commands (Kind::account, "", {}, false, false, "bounded", all);
    const auto plan = parse_command (entries, "period " + input);
    const auto s = std::any_cast<std::optional<DateSpec>> (plan.data);
    return shell_range (*shell_period (*s, day (4, 4, 2026)));
}
}

TEST(ShellColumns, fields_and_labels)
{
    auto qofbook = qof_book_new ();
    auto eur = gnc_commodity_new (qofbook, "Euro", "CURRENCY", "EUR", "", 100);
    const auto n = [](int64_t a, int64_t b) { return gnc_numeric_create (a, b); };

    auto entry = std::make_shared<Row> (Kind::entry);
    entry->quantity = n (1, 3);
    entry->tax = {eur, n (2, 3)};
    entry->total = {eur, n (17, 3)};
    EXPECT_EQ (column (Kind::entry, "Date").text (*entry), shell_date (0));
    EXPECT_EQ (column (Kind::entry, "Qty").text (*entry), "1/3");
    EXPECT_EQ (column (Kind::entry, "Tax").text (*entry), money (eur, n (2, 3)));
    EXPECT_EQ (column (Kind::entry, "Total").text (*entry), money (eur, n (17, 3)));

    auto statement = std::make_shared<Row> (Kind::statement);
    statement->balance = Money{eur, n (0, 1)};
    statement->amount = Money{eur, n (-45, 1)};
    statement->allocation = Allocation::offset;
    EXPECT_EQ (column (Kind::statement, "Amount").text (*statement), money (eur, n (-45, 1)));
    EXPECT_EQ (column (Kind::statement, "Balance").text (*statement), money (eur, n (0, 1)));
    EXPECT_EQ (column (Kind::statement, "Document").text (*statement), "Unallocated lot");
    EXPECT_EQ (column (Kind::statement, "Type").text (*statement), "Lot offset");

    auto pay = [&](Allocation a, int64_t num)
    {
        auto r = std::make_shared<Row> (Kind::payment);
        r->allocation = a;
        r->amount = Money{eur, n (num, 3)};
        return RowRef{r};
    };
    const auto cash = pay (Allocation::cash, -1), refund = pay (Allocation::cash, 1),
        offset = pay (Allocation::offset, -2);
    EXPECT_EQ (column (Kind::payment, "Amount").text (*cash), money (eur, n (-1, 3)));
    EXPECT_EQ (column (Kind::payment, "Type").text (*cash), "Bank/cash payment");
    EXPECT_EQ (settlement_state (false, n (0, 1), {cash}), "cash");
    EXPECT_EQ (settlement_state (false, n (0, 1), {cash, offset}), "closed");
    EXPECT_EQ (settlement_state (false, n (0, 1), {cash, refund}), "closed");
    EXPECT_EQ (settlement_state (false, n (0, 1), {}), "closed");
    EXPECT_EQ (settlement_state (true, n (0, 1), {offset}), "credit-applied");
    EXPECT_EQ (settlement_state (true, n (-1, 3), {}), "credit-open");
    EXPECT_EQ (settlement_state (false, n (-1, 3), {cash}), "excess");
    EXPECT_EQ (settlement_state (false, n (1, 3), {cash}), "partial");
    EXPECT_EQ (settlement_state (false, n (1, 1), {}), "unpaid");

    auto split = std::make_shared<Row> (Kind::split);
    EXPECT_EQ (column (Kind::split, "Value").text (*split), "");
    EXPECT_TRUE (column (Kind::split, "Value").optional);
    for (const auto& c : split_columns ())
    {
        if (c.title == "Value")
        {
            EXPECT_FALSE (c.optional);
        }
    }
    EXPECT_FALSE (has_column (columns_for (Kind::transaction), "Links"));
    EXPECT_TRUE (has_column (columns_for (Kind::transaction, true), "Links"));

    gnc_commodity_destroy (eur);
    qof_book_destroy (qofbook);
}

TEST(ShellDates, periods)
{
    EXPECT_EQ (resolve ("today"), "2026-04-04 through 2026-04-04");
    EXPECT_EQ (resolve ("yesterday"), "2026-04-03 through 2026-04-03");
    EXPECT_EQ (resolve ("2024-02-29"), "2024-02-29 through 2026-04-04");
    EXPECT_EQ (resolve ("1970-01-01 1970-01-01"), "1970-01-01 through 1970-01-01");
    EXPECT_EQ (resolve ("2024-03-10 2024-11-03"), "2024-03-10 through 2024-11-03");
    EXPECT_EQ (resolve ("last-week"), "2026-03-23 through 2026-03-29");
    EXPECT_EQ (resolve ("last-quarter"), "2026-01-01 through 2026-03-31");
    for (auto bad : {"2025-02-29", "2026-04-04 2026-04-03", "2025-1-1", "1/2/03", "2025-13-10"})
        EXPECT_THROW (resolve (bad), ShellError) << bad;

    auto last = spec (DateSpec::Type::last);
    const auto march = *shell_period (last, day (4, 4, 2024));
    const auto feb = adjacent_period (march, -1, march);
    EXPECT_EQ (shell_range (feb), "2024-02-01 through 2024-02-29");
    EXPECT_TRUE (adjacent_period (feb, 1, march) == march);
    last.unit = Unit::week;
    const auto week = *shell_period (last, day (11, 3, 2024));
    EXPECT_EQ (shell_range (adjacent_period (week, 1, week)), "2024-03-11 through 2024-03-17");

    const auto t = day (15, 2, 2024);
    EXPECT_EQ (shell_range (calendar_period (Unit::month, t)), "2024-02-01 through 2024-02-29");
    EXPECT_EQ (shell_range (calendar_period (Unit::quarter, t)), "2024-01-01 through 2024-03-31");
    EXPECT_EQ (shell_range (calendar_period (Unit::year, t)), "2024-01-01 through 2024-12-31");
    EXPECT_EQ (shell_range (calendar_period (Unit::week, t)), "2024-02-12 through 2024-02-18");

    const auto jan = *shell_period (month (2006, 1));
    EXPECT_EQ (shell_range (jan), "2006-01-01 through 2006-01-31");
    EXPECT_EQ (shell_range (adjacent_period (jan, -1, jan, day (17, 5, 2001))),
               "2001-05-01 through 2001-05-31");
}

// Ordinary steps and explicit dates do not need a query. Jumps choose the
// nearest match outside both inclusive boundaries, in any scan order.
TEST(ShellDates, activity_jumps)
{
    const auto march = *shell_period (month (2024, 3));
    const auto original = listing_window (month (2024, 3), {}, no_activity);
    const auto room = account_row (nullptr);
    ActivityIndex index;
    int calls = 0;
    auto scan = [&](const Visit& visit)
    {
        ++calls;
        for (auto t : {day (1, 12, 2024), march.first, day (1, 1, 2023), march.last,
                       day (5, 6, 2024), day (3, 1, 2024)})
            visit (t);
    };
    const Activity activity = [&]() -> const std::vector<time64>&
    {
        return index.get (room.get (), "(find \"gas\")", 0, scan);
    };
    auto change = [&](const DateSpec& s) { return listing_window (s, original, activity); };
    using Type = DateSpec::Type;
    EXPECT_FALSE (change (spec (Type::all)));
    EXPECT_TRUE (change (month (2024, 3))->period == original->period);
    EXPECT_EQ (range (change (spec (Type::step, -1))), "2024-02-01 through 2024-02-29");
    EXPECT_EQ (calls, 0);
    EXPECT_EQ (range (change (spec (Type::automatic))), "2024-12-01 through 2024-12-31");
    EXPECT_EQ (range (change (spec (Type::skip, -1))), "2024-01-01 through 2024-01-31");
    const auto next = change (spec (Type::skip, 1));
    EXPECT_EQ (range (next), "2024-06-01 through 2024-06-30");
    EXPECT_TRUE (next->anchor == original->anchor);
    EXPECT_EQ (calls, 1);
    EXPECT_THROW (listing_window (spec (Type::skip, 1), original, no_activity), ShellError);
}

// One sorted set of dates is retained. The scope, query and civil day must
// all match before it can be reused.
TEST(ShellDates, activity_index)
{
    const auto a = account_row (nullptr), b = account_row (nullptr);
    ActivityIndex index;
    int calls = 0;
    auto scan = [&](const Visit& visit)
    {
        ++calls;
        for (time64 t : {42LL, 0LL, -1LL, 42LL, 0LL, 2147483648LL})
            visit (t);
    };
    auto lookup = [&](const RowRef& room, const char* plan, time64 today)
    {
        return index.get (room.get (), plan, today, scan);
    };
    EXPECT_EQ (lookup (a, "(register #f)", 0), (std::vector<time64>{-1, 0, 42, 2147483648LL}));
    lookup (a, "(register #f)", 0);
    EXPECT_EQ (calls, 1);
    lookup (a, "(register #t)", 0);
    lookup (b, "(register #t)", 0);
    lookup (b, "(register #t)", 1);
    lookup (a, "(register #f)", 0);
    EXPECT_EQ (calls, 5);
    EXPECT_TRUE (index.get (a.get (), "(find \"none\")", 1, [](const Visit&) {}).empty ());
    EXPECT_TRUE (lookup (a, "(find \"none\")", 1).empty ());
    EXPECT_EQ (calls, 5);
}

// A 28-day interval can coincide with February without becoming monthly.
TEST(ShellDates, stride_is_preserved)
{
    auto span = spec (DateSpec::Type::span);
    span.y = 2023;
    span.m = 1;
    span.d = 4;
    span.end = {{2023, 1, 31}};
    const auto step = spec (DateSpec::Type::step, 1);
    const auto jan = listing_window (span, {}, no_activity);
    const auto feb = listing_window (step, jan, no_activity);
    const auto mar = listing_window (step, feb, no_activity);
    const auto reset = listing_window (month (2023, 2), mar, no_activity);
    EXPECT_EQ (range (feb), "2023-02-01 through 2023-02-28");
    EXPECT_EQ (range (mar), "2023-03-01 through 2023-03-28");
    EXPECT_TRUE (mar->anchor == jan->period);
    EXPECT_TRUE (listing_window (spec (DateSpec::Type::step, -1), mar, no_activity)->period
                 == feb->period);
    EXPECT_EQ (range (listing_window (step, reset, no_activity)),
               "2023-03-01 through 2023-03-31");
}

TEST(ShellCommands, completion)
{
    const auto empty = commands (Kind::book, "", {}, false, true, "",
                                 [](const std::string&) { return false; });
    auto words = [](const Commands& c, const std::string& line = "")
    {
        return completions (c, line, "");
    };
    auto member = [](const Strings& list, const char* name)
    {
        return std::find (list.begin (), list.end (), name) != list.end ();
    };
    for (auto name : {"employees", "customers", "vendors", "jobs", "invoices", "bills",
                      "vouchers", "credits", "date", "status", "overdue"})
        EXPECT_FALSE (member (words (empty), name)) << name;
    EXPECT_TRUE (member (words (empty), "accounts"));
    EXPECT_EQ (parse_command (empty, "c").repr, "(clear)");
    EXPECT_FALSE (member (words (account ()), "debug"));

    const Directory names = [](const std::string& kind) -> Strings
    {
        if (kind == "account") return {"Assets:Cash Box", "Assets:Bank"};
        if (kind == "vendor") return {"Caf\u00e9 South", "V-042"};
        if (kind == "invoice") return {"INV-123", "INV-123", "today"};
        throw std::runtime_error{"Unexpected directory lookup " + kind};
    };
    auto complete = [&](const char* line, const char* word)
    {
        return completions (account (), line, word, names);
    };
    EXPECT_EQ (complete ("  he", "he"), Strings{"help"});
    EXPECT_EQ (complete ("acc assets:b", "b"), Strings{"Bank"});
    EXPECT_EQ (complete ("account Assets:Cash B", "B"), Strings{"Box"});
    EXPECT_EQ (complete ("VENDOR Caf\u00e9 S", "S"), Strings{"South"});
    EXPECT_EQ (complete ("vendor v-", "v-"), Strings{"V-042"});
    EXPECT_EQ (complete ("inv INV-", "INV-"), Strings{"INV-123"});
    EXPECT_EQ (complete ("invoice to", "to"), Strings{"today"});
    EXPECT_EQ (complete ("bill STATUS ov", "ov"), Strings{"overdue"});
    EXPECT_EQ (complete ("bill date last-m", "last-m"), Strings{"last-month"});
    EXPECT_EQ (complete ("period au", "au"), Strings{"auto"});
    EXPECT_EQ (complete ("reg all t", "t"), Strings{"tree"});
    EXPECT_EQ (complete ("set verb su", "su"), Strings{"superbrief"});
    EXPECT_EQ (complete ("? reg", "reg"), Strings{"register"});
    EXPECT_TRUE (completions (at_book (), "reg last-m", "last-m", names).empty ());
    for (auto line : {"find ", "debug ", "reg tree ", "set invalid ", "inv status open ", "b ",
                      "unknown "})
        EXPECT_TRUE (complete (line, "").empty ()) << line;
    EXPECT_TRUE (member (words (at_book (), "invoice "), "date"));
    EXPECT_TRUE (member (words (at_book (), "bills "), "status"));
    EXPECT_TRUE (member (words (account ()), "accounts"));
    EXPECT_TRUE (member (words (account (), "reg "), "last-quarter"));
    EXPECT_FALSE (member (words (at_book ()), "period"));
    for (auto name : {"balance", "latest", "summary", "transactions", "splits"})
        EXPECT_FALSE (member (words (account ()), name)) << name;
}

TEST(ShellCommands, catalogue)
{
    // Fresh declarations compare by value, so unchanged menus stay hidden.
    const auto first = account (), second = account ();
    ASSERT_EQ (first.size (), second.size ());
    for (size_t i = 0; i < first.size (); ++i)
    {
        EXPECT_EQ (first[i].usage (), second[i].usage ());
        EXPECT_EQ (first[i].label, second[i].label);
        EXPECT_EQ (first[i].target.repr, second[i].target.repr);
    }
    const auto book = at_book ();
    EXPECT_EQ (find_command (first, "register")->usage (), "register [period] [tree]");
    EXPECT_TRUE (find_command (book, "invoices")->global);
    EXPECT_TRUE (command_documents (*find_command (book, "invoices")));
    EXPECT_FALSE (find_command (first, "period")->global);
    EXPECT_FALSE (find_command (first, ">"));
    using Type = ListingPlan::Type;
    EXPECT_EQ (listing_default (Type::register_, true), "inherit");
    EXPECT_EQ (listing_default (Type::documents, true), "latest");
    EXPECT_EQ (listing_default (Type::documents, false), "all");

    // Every advertised command has a valid example for debug commands.
    for (const auto& entries : {first, commands (Kind::owner, "job", {}, true, false, "bounded", all)})
        for (const auto& e : entries)
        {
            const auto& x = e.form->example;
            EXPECT_NO_THROW (parse_command (entries, x.empty () ? e.name : e.name + " " + x));
        }

    auto options = default_settings ();
    options["screen"] = "off";
    EXPECT_EQ (default_settings ().at ("screen"), "auto");
}

TEST(ShellCommands, parsing)
{
    EXPECT_EQ (parse ("debug"), "(debug)");
    EXPECT_EQ (book_parse ("DEBUG ROWS"), "(debug \"rows\")");
    for (auto bad : {"deb", "help debug", "debug rows 2", "debug eval", "debug object",
                     "debug kvp", "b", "balance", "latest", "summary", "transactions", "splits",
                     "set commands off", "set commands always", "set colour o", "set date all",
                     "set date last-month", "period invalid", "go", "go 1", "go 1 2", "go 1.5",
                     "help extra", "help register tree", "register period", "set commands on",
                     "list last week transactions"})
        EXPECT_THROW (parse (bad), ShellError) << bad;
    const std::vector<std::pair<const char*, const char*>> at_account{
        {"set", "(set)"}, {"set v", "(set \"verbosity\")"},
        {"set verb sup", "(verbosity superbrief)"}, {"set c", "(set \"colour\")"},
        {"period last-quarter", "(period (last 1 quarter))"}, {"period auto", "(period auto)"},
        {"period 2024-02", "(period (month 2024 2))"},
        {"period quarter", "(period (calendar quarter))"}, {"period all", "(period all)"},
        {"[", "(page -1)"}, {"]", "(page 1)"}, {"?", "(help)"},
        {"help reg", "(help \"register\")"}, {"? acc", "(help \"account\")"},
        {"help accounts", "(help \"accounts\")"},
        {"reg this-month tree", "(register (this month) #t)"}, {"register", "(register #f #f)"},
        {"account Assets:Cash Box", "(enter account \"Assets:Cash Box\")"}, {"3", "(row 3)"},
        {"acc", "(children)"}, {"accounts", "(accounts)"},
        {"acc Expenses:Auto", "(enter account \"Expenses:Auto\")"}};
    for (const auto& [line, plan] : at_account)
        EXPECT_EQ (parse (line), plan) << line;

    const std::vector<std::pair<const char*, const char*>> at_root{
        {"help <period>", "(help period)"}, {"help command", "(help \"help\")"},
        {"cus", "(owners customer)"}, {"customers John Doe", "(enter customer \"John Doe\")"},
        {"ven", "(owners vendor)"}, {"emp E123", "(enter employee \"E123\")"},
        {"job", "(owners job)"}, {"inv", "(query (documents #f (invoice)) #f)"},
        {"inv STATUS overdue", "(query (documents overdue (invoice)) #f)"},
        {"bil date last-month", "(query (documents #f (bill)) (last 1 month))"},
        {"credits date 2025-02-01 2025-02-28",
         "(query (documents #f (credit)) (span (2025 2 1) (2025 2 28)))"},
        {"vouchers status paid", "(query (documents paid (voucher)) #f)"}};
    for (const auto& [line, plan] : at_root)
        EXPECT_EQ (book_parse (line), plan) << line;
    for (std::string id : {"000123", "overdue", "today", "all", "last-month", "2026-01-01", "My ID"})
        EXPECT_EQ (book_parse ("inv " + id), "(enter invoice \"" + id + "\")");
    for (auto bad : {"inv date", "inv status", "inv status unknown", "inv status paid extra",
                     "inv date 000123", "inv date today extra", "c"})
        EXPECT_THROW (book_parse (bad), ShellError) << bad;

    const auto owner = commands (Kind::owner, "vendor", {}, true, false, "", all);
    auto at_owner = [&](const char* s) { return parse_command (owner, s).repr; };
    EXPECT_EQ (at_owner ("documents"),
               "(query (owner-documents (invoice bill credit voucher payment)) #f)");
    EXPECT_EQ (at_owner ("payments all"), "(query (owner-documents (payment)) all)");
    EXPECT_EQ (at_owner ("statement this-year"), "(query statement (this year))");
    EXPECT_EQ (at_owner ("balance"), "(query balance #f)");
    EXPECT_EQ (at_owner ("latest"), "(query latest-payment #f)");
}

TEST(ShellCommands, linked_views)
{
    auto link = [](const char* name) { return Link{name, "Open", {}}; };
    const auto tx = commands (Kind::transaction, "", {link ("invoice")}, true, true, "", all);
    auto at_tx = [&](const char* s) { return parse_command (tx, s).repr; };
    EXPECT_EQ (at_tx ("acc"), "(accounts)");
    EXPECT_THROW (at_tx ("splits"), ShellError);
    EXPECT_THROW (at_tx ("document"), ShellError);
    EXPECT_EQ (at_tx ("account Cash"), "(enter account \"Cash\")");
    EXPECT_EQ (at_tx ("inv"), "(follow invoice)");
    EXPECT_EQ (at_tx ("invoices"), "(query (documents #f (invoice)) #f)");
    EXPECT_EQ (at_tx ("inv 123"), "(enter invoice \"123\")");
    EXPECT_EQ (at_tx ("next"), "(sibling 1)");
    EXPECT_EQ (at_tx ("previous"), "(sibling -1)");
    for (auto name : {"other", "payment", "document", "splits", "period", "<", ">", "<<", ">>"})
        EXPECT_FALSE (find_command (tx, name)) << name;

    const auto doc = commands (Kind::document, "customer",
                               {link ("customer"), link ("posting")}, true, true, "", all);
    for (auto name : {"period", "entries", "owner", "payments", "due", "balance", "statement"})
        EXPECT_FALSE (find_command (doc, name)) << name;
    EXPECT_EQ (parse_command (doc, "customer").repr, "(follow customer)");
    EXPECT_EQ (parse_command (doc, "posting").repr, "(follow posting)");
    EXPECT_EQ (parse_command (doc, "up").repr, "(up)");

    const auto dated = commands (Kind::account, "", {}, true, true, "bounded", all);
    const std::vector<std::pair<const char*, const char*>> steps{
        {">>", "(skip 1)"}, {"<<", "(skip -1)"}, {">", "(step 1)"}, {"<", "(step -1)"}};
    for (const auto& [line, plan] : steps)
        EXPECT_EQ (parse_command (dated, line).repr, plan);
}

// View descriptors must work without a session or an open book.
TEST(ShellViews, descriptors)
{
    const Ref home = std::make_shared<Row> (Kind::book);
    const auto owner = owner_row (nullptr);
    const auto acct = account_row (nullptr);
    const auto tx = std::make_shared<Row> (Kind::transaction);
    EXPECT_EQ (focus_key (as_row (*home)), "book");
    EXPECT_EQ (focus_title (as_row (*home)), "/");
    EXPECT_TRUE (focus_links (*acct).empty ());
    EXPECT_FALSE (focus_owner (*tx));
    const auto plan = [](const Ref& room)
    {
        return std::get<PlanRef> (focus_contents (room, nullptr))->repr ();
    };
    EXPECT_EQ (plan (acct), "(account)");
    EXPECT_EQ (plan (owner), "(owner-documents (invoice bill credit voucher payment))");
    EXPECT_EQ (focus_up (*tx, make_frame (home).get (), home), home);
    const auto up = focus_up (*tx, make_frame (acct).get (), home);
    EXPECT_EQ (as_row (*up).account, acct->account);
}

int main (int argc, char** argv)
{
    qof_init ();
    ::testing::InitGoogleTest (&argc, argv);
    return RUN_ALL_TESTS ();
}
