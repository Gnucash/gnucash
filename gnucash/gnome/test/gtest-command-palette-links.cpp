/* SPDX-License-Identifier: GPL-2.0-or-later */
#include <config.h>

#include <gtest/gtest.h>

#include "gnc-command-palette-links.hpp"

#include "SX-book.h"
#include "cashobjects.h"
#include "gncCustomer.h"
#include "gncEntry.h"
#include "qof.h"

using namespace gnc::palette;
using Words = std::vector<std::string>;

namespace
{
Words words (const Links& links)
{
    Words result;
    for (const auto& link : links)
        result.push_back (link.word);
    return result;
}

/* word is a pointer: GCC 14 takes the returned reference to be bound to a
 * temporary std::string argument (-Wdangling-reference). */
const Link& find (const Links& links, const char* word)
{
    for (const auto& link : links)
        if (link.word == word)
            return link;
    throw std::runtime_error{std::string{"no link "} + word};
}

class Jumps : public testing::Test
{
protected:
    QofBook* book = qof_book_new ();
    gnc_commodity* aud = gnc_commodity_table_insert
        (gnc_commodity_table_get_table (book),
         gnc_commodity_new (book, "Dollar", "CURRENCY", "AUD", "", 100));
    Account* bank = account ("Bank", ACCT_TYPE_BANK);
    Account* receivable = account ("Receivable", ACCT_TYPE_RECEIVABLE);
    Account* income = account ("Income", ACCT_TYPE_INCOME);
    GncInvoice* invoice = gncInvoiceCreate (book);

    Account* account (const char* name, GNCAccountType type)
    {
        auto root = gnc_book_get_root_account (book);
        auto result = xaccMallocAccount (book);
        xaccAccountBeginEdit (result);
        xaccAccountSetName (result, name);
        xaccAccountSetType (result, type);
        xaccAccountSetCommodity (result, aud);
        gnc_account_append_child (root, result);
        xaccAccountCommitEdit (result);
        return result;
    }

    Jumps ()
    {
        auto customer = gncCustomerCreate (book);
        gncCustomerSetID (customer, "C001");
        gncCustomerSetName (customer, "Kingfisher Cafe");
        gncCustomerSetCurrency (customer, aud);
        GncOwner owner;
        gncOwnerInitCustomer (&owner, customer);
        gncInvoiceSetID (invoice, "INV-1");
        gncInvoiceSetCurrency (invoice, aud);
        gncInvoiceSetOwner (invoice, &owner);
        gncInvoiceSetDateOpened (invoice, gnc_dmy2time64 (1, 12, 2026));

        auto entry = gncEntryCreate (book);
        gncEntrySetDate (entry, gnc_dmy2time64 (1, 12, 2026));
        gncEntrySetQuantity (entry, gnc_numeric_create (1, 1));
        gncEntrySetInvPrice (entry, gnc_numeric_create (100, 1));
        gncEntrySetInvAccount (entry, income);
        gncInvoiceAddEntry (invoice, entry);
    }

    ~Jumps () override { qof_book_destroy (book); }

    Transaction* post ()
    {
        return gncInvoicePostToAccount (invoice, receivable,
                                        gnc_dmy2time64 (1, 12, 2026),
                                        gnc_dmy2time64 (15, 12, 2026),
                                        "memo", TRUE, FALSE);
    }

    void pay (int amount)
    {
        gncInvoiceApplyPayment (invoice, nullptr, bank, gnc_numeric_create (amount, 1),
                                gnc_numeric_create (1, 1),
                                gnc_dmy2time64 (10, 12, 2026), "", "EFT");
    }

    Split* split_in (Account* acct, int which = 0)
    {
        return static_cast<Split*> (g_list_nth_data
            (xaccAccountGetSplitList (acct), which));
    }
};

TEST_F (Jumps, from_the_posting_row)
{
    auto posted = post ();
    auto row = split_in (receivable);
    auto links = transaction_links (posted, row);
    EXPECT_EQ (words (links), (Words{"invoice", "owner", "account"}));
    EXPECT_EQ (find (links, "invoice").targets.front ().name, "INV-1");
    EXPECT_EQ (find (links, "account").targets.front ().name, "Income");

    pay (40);
    pay (30);
    links = transaction_links (posted, row);
    const auto& payment = find (links, "payment");
    ASSERT_EQ (payment.targets.size (), 2u);
    // Payments go to the bank side.
    for (const auto& t : payment.targets)
        EXPECT_EQ (t.name, "Bank");
}

TEST_F (Jumps, from_a_payment_row)
{
    post ();
    pay (40);
    auto row = split_in (bank);
    auto links = transaction_links (xaccSplitGetParent (row), row);
    EXPECT_EQ (words (links), (Words{"invoice", "owner", "account"}));
    EXPECT_EQ (find (links, "account").targets.front ().name, "Receivable");
}

TEST_F (Jumps, from_the_invoice)
{
    EXPECT_EQ (words (invoice_links (invoice, nullptr)), Words{"owner"});
    post ();
    pay (40);
    auto links = invoice_links (invoice, income);
    EXPECT_EQ (words (links), (Words{"payment", "owner", "posting", "account"}));
    EXPECT_EQ (find (links, "payment").targets.front ().name, "Bank");
    EXPECT_EQ (find (links, "posting").targets.front ().name, "Receivable");
}

TEST_F (Jumps, to_the_scheduled_transaction_and_document)
{
    auto posted = post ();
    auto sx = xaccSchedXactionMalloc (book);
    xaccSchedXactionSetName (sx, "Retainer");
    gnc_sxes_add_sx (gnc_book_get_schedxactions (book), sx);
    xaccTransBeginEdit (posted);
    g_object_set (posted, "from-sched-xaction", qof_instance_get_guid (sx), nullptr);
    xaccTransSetDocLink (posted, "https://example.org/1");
    xaccTransCommitEdit (posted);

    auto links = transaction_links (posted, split_in (receivable));
    EXPECT_EQ (find (links, "sx").targets.front ().name, "Retainer");
    EXPECT_EQ (find (links, "link").targets.front ().uri, "https://example.org/1");
}

TEST_F (Jumps, from_lists)
{
    EXPECT_EQ (words (account_links (bank)), Words{"register"});
    EXPECT_EQ (words (account_links (gnc_book_get_root_account (book))),
               (Words{"register", "register tree"}));
    EXPECT_EQ (words (owner_links (gncInvoiceGetOwner (invoice))),
               (Words{"documents", "edit"}));
    EXPECT_TRUE (transaction_links (nullptr, nullptr).empty ());
    EXPECT_TRUE (account_links (nullptr).empty ());
    EXPECT_TRUE (scheduled_links (nullptr).empty ());
}
}

int main (int argc, char** argv)
{
    qof_init ();
    cashobjects_register ();
    testing::InitGoogleTest (&argc, argv);
    return RUN_ALL_TESTS ();
}
