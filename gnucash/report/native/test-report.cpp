// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <Account.h>
#include <Split.h>
#include <Transaction.h>
#include <gnc-commodity.h>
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
    };

    Options opts {"pnl", "2024-01-01", {"2024-01-31", "2024-02-29"}, true};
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
        lookup (name).generate (book, dates, true, [&](const Row& row) { output.push_back (row); });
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
        render (book, opts, format, out);
        return out.str ();
    };
    CHECK (output ("summary", "html").find ("A&amp;B &lt;bank&gt;") != std::string::npos);
    CHECK (output ("journal", "html").find ("gnc-register:trans-guid=") != std::string::npos);
    CHECK (output ("journal", "csv").find ("\"Sale, \"\"one\"\"\"") != std::string::npos);
    CHECK (output ("pnl", "text").find ("7.51") != std::string::npos);
    CHECK (output ("journal", "json").find ("\"num\":\"1001\"") != std::string::npos);
    rejects ([&] { output ("pnl", "unknown"); });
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
