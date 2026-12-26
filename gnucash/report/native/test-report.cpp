// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <Account.h>
#include <Split.h>
#include <gncInvoice.h>
#include <gncCustomer.h>
#include <gncEntry.h>
#include <gncOwner.h>
#include <Transaction.h>
#include <gnc-commodity.h>
#include <gnc-pricedb.h>
#include <qof.h>
#include <iostream>
#include <stdexcept>
#include <sstream>

using namespace gnc::report;

#define CHECK(expr) do { if (!(expr)) throw std::runtime_error (#expr); } while (false)

template<typename F>
void rejects (F f)
{
    try { f (); }
    catch (const std::exception&) { return; }
    throw std::runtime_error ("Expected an exception");
}

static void
test_dates ()
{
    rejects ([] { lookup ("unknown"); });
    for (const auto& report : registry ())
        CHECK (&lookup (report.name) == &lookup (report.guid));
    rejects ([] { periods ({"pnl", "2023-02-29", {"2023-03-31"}}); });
    rejects ([] { periods ({"pnl", "", {"2024-02-29", "2024-02-29"}}); });
    rejects ([] { periods ({"pnl", "2024-01-02", {"2024-01-01"}}); });
    Options monthly {"pnl", "relative:start-prev-month", {"relative:end-prev-month"}};
    auto saved = deserialize (serialize (monthly));
    auto feb = periods (saved, gnc_dmy2time64 (3, 3, 2024));
    CHECK (feb.front ().start == gnc_dmy2time64 (1, 2, 2024));
    CHECK (feb.front ().label == "2024-02-29");
    CHECK (periods (saved, gnc_dmy2time64 (1, 1, 2025)).front ().label == "2024-12-31");
    rejects ([] { periods ({"pnl", "relative:unknown", {}}); });
    auto dates = periods ({"pnl", "2024-02-29", {"2024-02-29", "2024-03-31"}});
    CHECK (dates[0].end + 1 == dates[1].start);
    CHECK (dates[1].start == gnc_dmy2time64 (1, 3, 2024));
}

static void
test_book (QofBook* book)
{
    auto table = gnc_commodity_table_get_table (book);
    auto aud = gnc_commodity_table_lookup (table, GNC_COMMODITY_NS_CURRENCY, "AUD");
    auto usd = gnc_commodity_table_lookup (table, GNC_COMMODITY_NS_CURRENCY, "USD");
    CHECK (aud && usd);
    auto account = [&](const char* name, GNCAccountType type, gnc_commodity* unit)
    {
        auto a = xaccMallocAccount (book);
        xaccAccountBeginEdit (a);
        xaccAccountSetName (a, name);
        xaccAccountSetType (a, type);
        xaccAccountSetCommodity (a, unit);
        gnc_account_append_child (gnc_book_get_root_account (book), a);
        xaccAccountCommitEdit (a);
        return a;
    };
    auto bank = account ("A&B <bank>", ACCT_TYPE_BANK, aud);
    auto income = account ("Sales", ACCT_TYPE_INCOME, aud);
    auto expense = account ("Bills", ACCT_TYPE_EXPENSE, aud);
    auto equity = account ("Equity", ACCT_TYPE_EQUITY, aud);
    auto overseas = account ("USD", ACCT_TYPE_BANK, usd);
    account ("Empty", ACCT_TYPE_BANK, aud);
    auto post = [&](time64 date, Account* debit, Account* credit, int cents, bool closing = false)
    {
        auto tx = xaccMallocTransaction (book);
        xaccTransBeginEdit (tx);
        xaccTransSetCurrency (tx, aud);
        xaccTransSetDatePostedSecs (tx, date);
        xaccTransSetDescription (tx, "Sale, \"one\"");
        xaccTransSetIsClosingTxn (tx, closing);
        for (auto acc : {debit, credit})
        {
            auto s = xaccMallocSplit (book);
            xaccSplitSetParent (s, tx);
            xaccSplitSetAccount (s, acc);
            int n = acc == debit ? cents : -cents;
            xaccSplitSetAmount (s, gnc_numeric_create (acc == overseas ? n / 2 : n, 100));
            xaccSplitSetValue (s, gnc_numeric_create (n, 100));
        }
        xaccTransCommitEdit (tx);
        return tx;
    };

    Options opts {"pnl", "2024-01-01", {"2024-01-31", "2024-02-29"}, true};
    Report report {opts};
    std::ostringstream before;
    report.render (book, "text", before);
    rejects ([&] { report.render (nullptr, "text", before); });
    auto dates = periods (opts);
    post (dates[0].start - 1, bank, income, 500);
    post (dates[0].start, bank, income, 1001);
    post (dates[0].end, expense, bank, 250);
    post (dates[1].start, income, equity, 1501, true);
    post (dates[1].end, overseas, income, 600);
    post (dates[1].end + 1, bank, income, 300);
    auto rows = [&](const std::string& name)
    {
        std::vector<Row> output;
        lookup (name).generate (book, dates, opts, [&](const Row& row) { output.push_back (row); });
        return output;
    };
    auto amount = [](const Row& row, size_t index, int cents)
    {
        return gnc_numeric_equal (std::get<gnc_numeric> (row.at (index)), gnc_numeric_create (cents, 100));
    };
    auto find = [](const std::vector<Row>& data, const char* label, const char* unit) -> const Row&
    {
        for (const auto& row : data)
            if (std::get<std::string> (row[0]) == label && std::get<std::string> (row[2]) == unit)
                return row;
        throw std::runtime_error (label);
    };
    auto a = gnc_commodity_get_unique_name (aud);
    auto u = gnc_commodity_get_unique_name (usd);
    auto pnl = rows ("pnl");
    CHECK (amount (find (pnl, "Net income", a), 3, 751));
    CHECK (amount (find (pnl, "Net income", a), 4, 600));
    auto bs = rows ("balance-sheet");
    CHECK (amount (find (bs, "Total Assets", a), 4, 1251));
    CHECK (amount (find (bs, "Total Assets", u), 4, 300));
    CHECK (amount (find (bs, "Unclosed earnings", a), 4, 350));
    auto trial = rows ("trial-balance");
    CHECK (amount (find (trial, "Total", a), 3, 1501));
    CHECK (amount (find (trial, "Total", a), 4, 1501));
    CHECK (rows ("summary").size () == 6);
    auto journal = rows ("journal");
    CHECK (journal.size () == 9);
    bool foreign = false;
    for (const auto& row : journal)
        if (std::get<std::string> (row[4]) == u)
            foreign = amount (row, 5, 300) && amount (row, 7, 600);
    CHECK (foreign);

    CHECK (serialize (deserialize (serialize (opts))) == serialize (opts));
    rejects ([] { deserialize ("{}"); });
    rejects ([] { deserialize ("(gnc:define-report)"); });
    auto output = [&](const std::string& name, const std::string& format)
    {
        std::ostringstream out;
        opts.report = name;
        Report {opts}.render (book, format, out);
        return out.str ();
    };
    CHECK (output ("summary", "html").find ("A&amp;B &lt;bank&gt;") != std::string::npos);
    CHECK (output ("journal", "html").find ("gnc-register:trans-guid=") != std::string::npos);
    CHECK (output ("journal", "csv").find ("\"Sale, \"\"one\"\"\"") != std::string::npos);
    CHECK (output ("pnl", "text").find ("7.51") != std::string::npos);
    CHECK (output ("journal", "json").find ("\"num\":\"1001\"") != std::string::npos);
    rejects ([&] { output ("pnl", "unknown"); });
    auto bars = output ("net-worth", "html");
    CHECK (bars.find ("<canvas id=\"plot1\"") != std::string::npos);
    CHECK (bars.find ("<canvas id=\"plot2\"") == std::string::npos);
    CHECK (output ("net-worth-line", "html").find ("{\"type\":\"line\",\"data\":") != std::string::npos);
    CHECK (output ("income-expense", "text").find ("Net income\t7.51\t6") != std::string::npos);

    std::ostringstream refreshed, restored;
    report.render (book, "text", refreshed);
    Report {deserialize (serialize (report.options ()))}.render (book, "text", restored);
    CHECK (report.options ().report == "pnl");
    CHECK (before.str () != refreshed.str ());
    CHECK (refreshed.str ().find ("7.51") != std::string::npos);
    CHECK (refreshed.str () == restored.str ());

    opts.title = "Saved <title> & name";
    CHECK (output ("pnl", "html").find ("<h1>Saved &lt;title&gt; &amp; name</h1>") != std::string::npos);
    CHECK (deserialize (serialize (opts)).title == opts.title);
    opts.title.clear ();
    auto plain = output ("journal", "json");
    opts.stylesheet = "ledger";
    CHECK (output ("journal", "html").find ("class=\"number neg\"") != std::string::npos);
    CHECK (deserialize (serialize (opts)).stylesheet == "ledger");
    CHECK (output ("journal", "json") == plain);
    opts.stylesheet = "compact";
    CHECK (output ("journal", "html").find ("font-size:10pt") != std::string::npos);
    opts.stylesheet = "</style><script>";
    rejects ([&] { serialize (opts); });
    rejects ([&] { output ("journal", "html"); });
    opts.stylesheet = "plain";
    auto legacy = deserialize (R"({"version":1,"template_guid":"0e94fd0277ba11e8825d43e27232c9d4","start":"","ends":[],"omit_zero":true})");
    CHECK (legacy.currency.empty () && legacy.report == "pnl");
    opts.currency = "AUD";
    rejects ([&] { output ("journal", "text"); });
    rejects ([&] { output ("balance-sheet", "text"); });
    auto quote = [&](time64 date, int numerator, int denominator)
    {
        auto price = gnc_price_create (book);
        gnc_price_begin_edit (price);
        gnc_price_set_commodity (price, usd);
        gnc_price_set_currency (price, aud);
        gnc_price_set_time64 (price, date);
        gnc_price_set_source (price, PRICE_SOURCE_USER_PRICE);
        gnc_price_set_typestr (price, "last");
        gnc_price_set_value (price, gnc_numeric_create (numerator, denominator));
        gnc_price_commit_edit (price);
        CHECK (gnc_pricedb_add_price (gnc_pricedb_get_db (book), price));
        gnc_price_unref (price);
    };
    quote (dates[1].end + 3600, 3, 1);
    rejects ([&] { output ("balance-sheet", "text"); });
    quote (dates[0].start + 3600, 2, 1);
    quote (dates[1].start + 3600, 5, 2);
    auto converted = rows ("balance-sheet");
    CHECK (amount (find (converted, "Total Assets", a), 4, 2001));
    CHECK (amount (find (converted, "Unrealized gains", a), 4, 150));
    CHECK (output ("net-worth", "text").find ("Net worth\t12.51\t20.01") != std::string::npos);
    opts.currency = "USD";
    auto inverse = rows ("pnl");
    CHECK (gnc_numeric_equal (std::get<gnc_numeric> (find (inverse, "Net income", u)[3]), gnc_numeric_create (751, 200)));
    CHECK (amount (find (inverse, "Net income", u), 4, 240));
    opts.currency = "AUD";
    for (auto source : {"nearest", "latest"})
    {
        opts.price_source = source;
        CHECK (amount (find (rows ("balance-sheet"), "Total Assets", a), 4, 2151));
        CHECK (serialize (deserialize (serialize (opts))) == serialize (opts));
    }
    opts.price_source = "invalid";
    rejects ([&] { output ("pnl", "text"); });
    opts.price_source = "before";
    opts.currency = "ZZZ";
    rejects ([&] { output ("pnl", "text"); });
    opts.currency.clear ();

    auto mixed = xaccMallocTransaction (book);
    xaccTransBeginEdit (mixed);
    xaccTransSetCurrency (mixed, aud);
    xaccTransSetDatePostedSecs (mixed, dates.front ().start);
    xaccTransSetDescription (mixed, "Ambiguous");
    for (auto acc : {bank, expense, equity, income})
    {
        auto s = xaccMallocSplit (book);
        xaccSplitSetParent (s, mixed);
        xaccSplitSetAccount (s, acc);
        auto n = gnc_numeric_create (acc == bank || acc == expense ? 1 : -1, 1);
        xaccSplitSetAmount (s, n);
        xaccSplitSetValue (s, n);
    }
    xaccTransCommitEdit (mixed);
    int ambiguous = 0;
    for (const auto& row : rows ("transactions"))
        if (auto link = std::get_if<Link> (&row[2]); link && link->text == "Ambiguous")
        {
            CHECK (std::get<std::string> (row[3]) == "Split Transaction");
            ++ambiguous;
        }
    CHECK (ambiguous == 4);

    auto ar = account ("Debtors", ACCT_TYPE_RECEIVABLE, aud);
    auto ap = account ("Creditors", ACCT_TYPE_PAYABLE, aud);
    post (dates[0].start, expense, ap, 700);
    auto customer = gncCustomerCreate (book);
    gncCustomerSetName (customer, "Test customer");
    gncCustomerSetID (customer, "C1");
    gncCustomerSetCurrency (customer, aud);
    GncOwner owner {};
    gncOwnerInitCustomer (&owner, customer);
    auto invoice = gncInvoiceCreate (book);
    gncInvoiceSetID (invoice, "INV-1");
    gncInvoiceSetOwner (invoice, &owner);
    gncInvoiceSetCurrency (invoice, aud);
    gncInvoiceSetDateOpened (invoice, dates[0].start);
    auto entry = gncEntryCreate (book);
    gncEntrySetDescription (entry, "Work");
    auto day = time64_to_gdate (dates[0].start);
    gncEntrySetDateGDate (entry, &day);
    gncEntrySetQuantity (entry, gnc_numeric_create (2, 1));
    gncEntrySetInvPrice (entry, gnc_numeric_create (1250, 100));
    gncEntrySetInvAccount (entry, income);
    gncInvoiceAddEntry (invoice, entry);
    CHECK (gncInvoicePostToAccount (invoice, ar, dates[0].start, dates[0].start, "", false, false));
    auto lines = rows ("invoice-lines");
    CHECK (lines.size () == 2 && amount (lines.back (), 10, 2500));
    rejects ([&] { rows ("receivables"); });
    dates.resize (1);
    auto receivables = rows ("receivables");
    CHECK (receivables.size () == 2 && amount (receivables.back (), 5, 2500));
    auto payables = rows ("payables");
    CHECK (payables.size () == 2 && amount (payables.back (), 9, 700));
    dates = periods ({"receivables", "", {"2024-02-01"}});
    CHECK (amount (rows ("receivables").back (), 6, 2500));

    auto trading = account ("Trading", ACCT_TYPE_TRADING, aud);
    post (dates[0].start, bank, trading, 100);
    qof_book_begin_edit (book);
    qof_instance_set (QOF_INSTANCE (book), "trading-accts", "t", nullptr);
    qof_book_commit_edit (book);
    CHECK (qof_book_use_trading_accounts (book));
    opts.currency = "AUD";
    dates = periods ({"balance-sheet", "", {"2024-02-29"}});
    auto traded = rows ("balance-sheet");
    CHECK (amount (find (traded, "Total Equity", a), 3, 1701));
    rejects ([&] { find (traded, "Unrealized gains", a); });

    auto checking = account ("Checking", ACCT_TYPE_BANK, aud);
    auto date = dates[0].end;
    post (gnc_dmy2time64 (1, 2, 2024), checking, income, 100);
    post (date, checking, equity, 200, true);
    auto cleared = post (gnc_dmy2time64 (2, 2, 2024), checking, income, 400);
    xaccSplitSetReconcile (xaccTransFindSplitByAccount (cleared, checking), CREC);
    auto reconciled = post (date, checking, income, 800);
    xaccSplitSetReconcile (xaccTransFindSplitByAccount (reconciled, checking), YREC);
    xaccTransVoid (post (date, checking, income, 1600), "Test void");
    char id[GUID_ENCODING_LENGTH + 1];
    guid_to_string_buff (xaccAccountGetGUID (checking), id);
    opts = Options {"transactions", "2024-02-01", {"2024-02-29"}};
    opts.account_guids = {id};
    auto check_filters = [&](TransactionFilters filters, size_t count, int net)
    {
        opts.transaction_filters = filters;
        opts = deserialize (serialize (opts));
        auto result = rows ("transactions");
        CHECK (result.size () == (count ? count + 2 : 1));
        if (count)
            CHECK (amount (result.back (), 7, net));
    };
    check_filters ({}, 3, 1300);
    check_filters ({"unreconciled"}, 1, 100);
    check_filters ({"cleared"}, 1, 400);
    check_filters ({"reconciled"}, 1, 800);
    check_filters ({"all", "void-only"}, 1, 1600);
    check_filters ({"cleared", "void-only"}, 0, 0);
    check_filters ({"all", "both", "include-both"}, 5, 3100);
    check_filters ({"all", "non-void-only", "closing-only"}, 1, 200);
    for (TransactionFilters invalid : {TransactionFilters {"invalid"}, TransactionFilters {"all", "invalid"},
                                       TransactionFilters {"all", "both", "invalid"}})
    {
        opts.transaction_filters = invalid;
        rejects ([&] { serialize (opts); });
    }
    opts.transaction_filters.emplace ();
    auto other = account ("Savings", ACCT_TYPE_BANK, aud);
    post (gnc_dmy2time64 (3, 2, 2024), other, income, 300);
    post (date, other, income, 1000);
    guid_to_string_buff (xaccAccountGetGUID (other), id);
    opts.account_guids.push_back (id);
    opts.transaction_sort.emplace ();
    auto check_order = [&](SortKey primary, SortKey secondary, std::vector<int> cents)
    {
        opts.transaction_sort = TransactionSort {primary, secondary};
        opts = deserialize (serialize (opts));
        auto result = rows ("transactions");
        CHECK (result.size () == cents.size () + 1);
        for (size_t i = 0; i < cents.size (); ++i)
            if (!amount (result[i + 1], 7, cents[i]))
                throw std::runtime_error (primary.key + "/" + secondary.key + " amount mismatch at row " +
                                          std::to_string (i + 1));
    };
    // Global ordering must allow account changes without introducing extra totals.
    check_order ({"amount"}, {"none"}, {100, 300, 400, 800, 1000, 2600});
    check_order ({"account-name", "descend", "monthly", true}, {"amount", "descend"},
                 {1000, 300, 1300, 800, 400, 100, 1300, 2600});
    check_order ({"reconciled-status"}, {"amount"}, {800, 400, 100, 300, 1000, 2600});
    check_order ({"date", "ascend", "monthly"}, {"amount", "descend"},
                 {1000, 800, 400, 300, 100, 2600, 2600});
    check_order ({"account-name", "ascend", "monthly", true}, {"date"},
                 {100, 400, 800, 1300, 1300, 300, 1000, 1300, 1300, 2600});
    // A global total must never combine AUD and USD.
    guid_to_string_buff (xaccAccountGetGUID (overseas), id);
    opts.account_guids.push_back (id);
    opts.transaction_sort = TransactionSort {{"amount"}, {"none"}};
    auto mixed_units = rows ("transactions");
    CHECK (mixed_units.size () == 9);
    CHECK (std::get<std::string> (mixed_units[7][6]) == "CURRENCY::AUD" && amount (mixed_units[7], 7, 2600));
    CHECK (std::get<std::string> (mixed_units[8][6]) == "CURRENCY::USD" && amount (mixed_units[8], 7, 300));
    opts.transaction_sort->grand_total = false;
    CHECK (rows ("transactions").size () == 7);
    for (SortKey invalid : {SortKey {"unknown"}, SortKey {"amount", "up"}, SortKey {"date", "ascend", "bad"}})
    {
        opts.transaction_sort->secondary = invalid;
        rejects ([&] { serialize (opts); });
    }
    opts.transaction_sort.reset ();
    opts.report = "ledger";
    rejects ([&] { serialize (opts); });
    opts.report = "transactions";
    opts.account_guids.clear ();
    rejects ([&] { serialize (opts); });

}

int main ()
{
    gnc_engine_init_static (0, nullptr);
    auto book = qof_book_new ();
    int result = 0;
    try
    {
        test_dates ();
        test_book (book);
    }
    catch (const std::exception& error)
    {
        std::cerr << error.what () << '\n';
        result = 1;
    }
    qof_book_destroy (book);
    gnc_engine_shutdown ();
    return result;
}
