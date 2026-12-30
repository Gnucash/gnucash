/***************************************************************************
 *            test-query.c
 *
 *  Tue Sep 27 19:12:41 2005
 *  Copyright  2005 GnuCash team
 ****************************************************************************/
/*
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, write to the Free Software
 *  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
 *  02110-1301, USA.
 */
#include <glib.h>

#include <config.h>
#include "qof.h"
#include "cashobjects.h"
#include "Transaction.h"
#include "TransLog.h"
#include "gnc-engine.h"
#include "test-engine-stuff.h"
#include "test-stuff.h"
#include <initializer_list>

static int
test_trans_query (Transaction *trans, gpointer data)
{
    QofBook *book = QOF_BOOK(data);
    GList *list;

    QofQuery *q = make_trans_query (trans, ALL_QT);
    qof_query_set_book (q, book);
    list = xaccQueryGetTransactions (q, QUERY_TXN_MATCH_ANY);
    qof_query_destroy (q);

    if (g_list_length (list) != 1)
    {
        failure_args ("test number returned", __FILE__, __LINE__,
                      "number of matching transactions %d not 1",
                      g_list_length (list));
        g_list_free (list);
        return 13;
    }

    if (list->data != trans)
    {
        failure ("matching transaction is wrong");
        g_list_free (list);
        return 13;
    }

    success ("found right transaction");
    g_list_free (list);

    return 0;
}

static void
test_query_sort (void)
{
    auto book = qof_book_new ();
    auto make_trans = [book](const char* num, const char* desc, int day)
    {
        auto trans = xaccMallocTransaction (book);
        // Keep these splitless transactions open until the queries finish.
        xaccTransBeginEdit (trans);
        xaccTransSetNum (trans, num);
        xaccTransSetDescription (trans, desc);
        xaccTransSetDate (trans, day, 1, 2020);
        return trans;
    };
    auto a = make_trans ("3", "alpha", 2);
    auto b = make_trans ("1", "bravo", 3);
    auto c = make_trans ("2", "charlie", 1);

    // Feed every subquery the same order, independent of collection traversal.
    // Number (b,c,a), description (a,b,c) and default date (c,a,b) all differ.
    auto source = qof_query_create_for (GNC_ID_TRANS);
    qof_query_set_book (source, book);
    qof_query_set_sort_order (source, qof_query_build_param_list (TRANS_NUM, nullptr), nullptr, nullptr);
    qof_query_run (source);

    auto q = qof_query_create_for (GNC_ID_TRANS);
    qof_query_set_book (q, book);
    auto check = [q, source](const char* name, Transaction* first, Transaction* second, Transaction* third)
    {
        auto rows = qof_query_run_subquery (q, source);
        do_test (g_list_length (rows) == 3 && rows->data == first &&
                 rows->next->data == second && rows->next->next->data == third, name);
    };

    // Leave the unused directions ascending to catch use of the wrong slot.
    auto description = [] { return qof_query_build_param_list (TRANS_DESCRIPTION, nullptr); };
    qof_query_set_sort_order (q, description (), nullptr, nullptr);
    qof_query_set_sort_increasing (q, TRUE, TRUE, TRUE);
    check ("primary only ascending", a, b, c);
    qof_query_set_sort_increasing (q, FALSE, TRUE, TRUE);
    check ("primary only descending", c, b, a);

    qof_query_set_sort_order (q, nullptr, description (), nullptr);
    qof_query_set_sort_increasing (q, TRUE, TRUE, TRUE);
    check ("secondary only ascending", a, b, c);
    qof_query_set_sort_increasing (q, TRUE, FALSE, TRUE);
    check ("secondary only descending", c, b, a);

    qof_query_set_sort_order (q, nullptr, nullptr, description ());
    qof_query_set_sort_increasing (q, TRUE, TRUE, TRUE);
    check ("tertiary only ascending", a, b, c);
    qof_query_set_sort_increasing (q, TRUE, TRUE, FALSE);
    check ("tertiary only descending", c, b, a);

    qof_query_set_sort_order (q, nullptr, nullptr, qof_query_build_param_list (QUERY_DEFAULT_SORT, nullptr));
    qof_query_set_sort_increasing (q, TRUE, TRUE, TRUE);
    check ("tertiary default ascending", c, a, b);
    qof_query_set_sort_increasing (q, TRUE, TRUE, FALSE);
    check ("tertiary default descending", b, a, c);

    qof_query_set_sort_order (q, nullptr, nullptr, nullptr);
    check ("no sort preserves input order", b, c, a);

    qof_query_destroy (q);
    qof_query_destroy (source);
    for (auto trans : {a, b, c})
    {
        xaccTransDestroy (trans);
        xaccTransCommitEdit (trans);
    }
    qof_book_destroy (book);
}

static void
run_test (void)
{
    QofSession *session;
    Account *root;
    QofBook *book;

    session = get_random_session ();
    book = qof_session_get_book (session);
    root = gnc_book_get_root_account (book);

    add_random_transactions_to_book (book, 20);

    xaccAccountTreeForEachTransaction (root, test_trans_query, book);

    qof_session_destroy (session);
}

int
main (int argc, char **argv)
{
    int i;

    qof_init();
    g_log_set_always_fatal((GLogLevelFlags)(G_LOG_LEVEL_CRITICAL | G_LOG_LEVEL_WARNING));

    xaccLogDisable ();

    /* Always start from the same random seed so we fail consistently */
    srand(0);
    if (!cashobjects_register())
    {
        failure("can't register cashbojects");
        goto cleanup;
    }

    test_query_sort ();

    /* Loop the test. */
    for (i = 0; i < 10; i++)
    {
        run_test ();
    }
    success("queries seem to work");

cleanup:
    qof_close();
    return get_rv();
}
