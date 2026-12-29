/* SPDX-License-Identifier: GPL-2.0-or-later */

#include <config.h>
#include "Account.h"
#include "gnc-autosave.h"
#include "gnc-engine.h"
#include "gnc-file.h"
#include "gnc-prefs-p.h"
#include "gnc-session.h"

static gboolean have_display;

static gdouble
interval (const gchar *group, const gchar *key)
{
    return 1.0;
}

static void
test_pending_without_window (void)
{
    if (!have_display)
    {
        g_test_skip ("Autosave window lookup requires a GTK display");
        return;
    }

    g_assert_false (gnc_file_open_request_active ());
    g_assert_false (gnc_file_save_request_active ());
    QofBook *book = qof_session_get_book (gnc_get_current_session ());
    g_assert_null (g_main_context_find_source_by_user_data (NULL, book));
    g_assert_nonnull (gnc_book_get_root_account (book));
    qof_book_mark_session_dirty (book);
    g_assert_true (qof_book_session_not_saved (book));
    gnc_autosave_dirty_handler (book, TRUE);
    GSource *timer = g_main_context_find_source_by_user_data (NULL, book);
    g_assert_nonnull (timer);

    /* Dispatch the timeout immediately, without sleeping or opening a window. */
    g_source_ref (timer);
    g_source_set_ready_time (timer, 0);
    g_main_context_iteration (NULL, FALSE);
    g_assert_true (timer == g_main_context_find_source_by_user_data (NULL, book));
    g_assert_cmpint (g_source_get_ready_time (timer), >, 0);
    g_source_unref (timer);

    g_assert_true (gnc_autosave_pause (book));
    g_assert_null (g_main_context_find_source_by_user_data (NULL, book));
    gnc_autosave_resume (book, TRUE);
    g_assert_nonnull (g_main_context_find_source_by_user_data (NULL, book));
    qof_book_mark_session_saved (book);
    gnc_autosave_dirty_handler (book, FALSE);
    g_assert_null (g_main_context_find_source_by_user_data (NULL, book));

    qof_book_mark_session_dirty (book);
    gnc_autosave_dirty_handler (book, TRUE);
    g_assert_true (gnc_autosave_pause (book));
    gnc_autosave_resume (book, FALSE);
    g_assert_null (g_main_context_find_source_by_user_data (NULL, book));
    gnc_clear_current_session ();
}

int
main (int argc, char **argv)
{
    have_display = gtk_init_check (NULL, NULL);
    g_test_init (&argc, &argv, NULL);
    gnc_engine_init_static (argc, argv);
    PrefsBackend prefs = {.get_float = interval};
    PrefsBackend *previous = prefsbackend;
    prefsbackend = &prefs;
    g_test_add_func ("/autosave/pending-without-window", test_pending_without_window);
    int result = g_test_run ();
    prefsbackend = previous;
    gnc_engine_shutdown ();
    return result;
}
