/*
 * gnc-autosave.c -- Functions related to the auto-save feature.
 *
 * Copyright (C) 2007 Christian Stimming <stimming@tuhh.de>
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License as
 * published by the Free Software Foundation; either version 2 of
 * the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>
 */

#include <config.h>

#include "gnc-autosave.h"

#include <glib/gi18n.h>
#include "gnc-engine.h"
#include "gnc-session.h"
#include "gnc-ui.h"
#include "gnc-file.h"
#include "gnc-window.h"
#include "gnc-prefs.h"
#include "gnc-main-window.h"

#include <qoflog.h>

#define GNC_PREF_AUTOSAVE_SHOW_EXPLANATION "autosave-show-explanation"
#define GNC_PREF_AUTOSAVE_INTERVAL         "autosave-interval-minutes"
#define AUTOSAVE_SOURCE_ID "autosave_source_id"
#define AUTOSAVE_DIALOG "autosave_dialog"
#define AUTOSAVE_PARENT "autosave_parent"
#define AUTOSAVE_PAUSED "autosave_paused"

enum { PAUSED_IDLE = 1, PAUSED_PENDING };

#ifdef G_LOG_DOMAIN
# undef G_LOG_DOMAIN
#endif
#define G_LOG_DOMAIN "gnc.gui.autosave"
static const QofLogModule log_module = G_LOG_DOMAIN;

enum
{
    YES_THIS_TIME = 1,
    YES_ALWAYS,
    NO_NEVER,
    NO_NOT_THIS_TIME
};

static void gnc_autosave_add_timer(QofBook *book);

static gboolean autosave_is_current(QofBook *book)
{
    return gnc_current_session_exist()
        && qof_session_get_book(gnc_get_current_session()) == book;
}

static gboolean autosave_can_save(QofBook *book)
{
    return autosave_is_current(book)
        && !qof_book_shutting_down(book)
        && !qof_book_is_readonly(book)
        && qof_book_session_not_saved(book);
}

gboolean gnc_autosave_confirmation_active(void)
{
    return gnc_current_session_exist()
        && qof_book_get_data(qof_session_get_book(gnc_get_current_session()), AUTOSAVE_DIALOG) != NULL;
}

static void autosave_save(GtkWindow *parent)
{
    DEBUG("Really trigger auto-save now.\n");
    if (GNC_IS_WINDOW(parent))
        gnc_window_set_progressbar_window(GNC_WINDOW(parent));

    gnc_file_save(parent);

    gnc_window_set_progressbar_window(NULL);
}

static void autosave_forget_dialog(GtkWidget *dialog, QofBook *book)
{
    qof_book_set_data_fin(book, AUTOSAVE_DIALOG, NULL, NULL);
    g_object_set_data(G_OBJECT(dialog), AUTOSAVE_PARENT, NULL);
    /* A reference to the destroyed dialog must not keep the book callbacks. */
    g_signal_handlers_disconnect_by_data(dialog, book);
}

static gboolean autosave_live_window(GtkWidget *window)
{
    return GNC_IS_MAIN_WINDOW(window) && gtk_widget_get_mapped(window)
        && !gtk_widget_in_destruction(window)
        && !gnc_main_window_is_quitting(GNC_MAIN_WINDOW(window));
}

static GtkWindow *autosave_find_window(void)
{
    GtkWindow *parent = gnc_ui_get_main_window(NULL);
    if (parent && autosave_live_window(GTK_WIDGET(parent)))
        return parent;

    GList *windows = gtk_window_list_toplevels();
    parent = NULL;
    for (GList *w = windows; w; w = w->next)
        if (autosave_live_window(w->data))
        {
            parent = w->data;
            break;
        }
    g_list_free(windows);
    return parent;
}

static void autosave_dialog_destroyed(GtkWidget *dialog, QofBook *book)
{
    GtkWidget *parent = g_object_get_data(G_OBJECT(dialog), AUTOSAVE_PARENT);
    autosave_forget_dialog(dialog, book);

    /* Explicit cancellation and responses disconnect this handler first.
       Losing only the parent must not leave a still-dirty book unscheduled. */
    if (parent && gtk_widget_in_destruction(parent)
        && !gnc_main_window_is_quitting(GNC_MAIN_WINDOW(parent))
        && autosave_can_save(book) && autosave_find_window())
        gnc_autosave_add_timer(book);
}

static void autosave_destroy_dialog(QofBook *book,
                                    [[maybe_unused]] gpointer key, gpointer data)
{
    if (!data)
        return;

    GtkWidget *dialog = data;
    autosave_forget_dialog(dialog, book);
    gtk_widget_destroy(dialog);
}

static void autosave_retry(QofBook *book)
{
    if (!autosave_can_save(book))
        return;
    if (qof_book_get_data(book, AUTOSAVE_PAUSED))
        qof_book_set_data_fin(book, AUTOSAVE_PAUSED, GINT_TO_POINTER(PAUSED_PENDING), NULL);
    else if (!qof_book_get_data(book, AUTOSAVE_SOURCE_ID) && autosave_find_window())
        gnc_autosave_add_timer(book);
}

static gboolean autosave_write_blocked(QofBook *book)
{
    return qof_book_get_data(book, AUTOSAVE_PAUSED)
        || gnc_file_save_request_active() || gnc_file_open_request_active();
}

static void autosave_response(GtkDialog *dialog, gint response, QofBook *book)
{
    g_autoptr(GtkWindow) parent = gtk_window_get_transient_for(GTK_WINDOW(dialog));
    if (parent)
        g_object_ref(parent);

    /* Clear the pending confirmation before preferences or saving can
       dispatch more callbacks. Only the response decides whether to retry. */
    g_autoptr(GObject) hold_book = g_object_ref(G_OBJECT(book));
    autosave_destroy_dialog(book, NULL, dialog);
    if (!parent || !autosave_live_window(GTK_WIDGET(parent)) || autosave_write_blocked(book))
    {
        autosave_retry(book);
        return;
    }
    if (!autosave_can_save(book))
        return;

    gnc_prefs_set_bool(GNC_PREFS_GROUP_GENERAL, GNC_PREF_AUTOSAVE_SHOW_EXPLANATION,
                       response != YES_ALWAYS && response != NO_NEVER);
    switch (response)
    {
    case YES_ALWAYS:
    case YES_THIS_TIME:
        if (!parent || !autosave_live_window(GTK_WIDGET(parent)) || autosave_write_blocked(book))
            autosave_retry(book);
        else if (autosave_can_save(book))
            autosave_save(parent);
        break;
    case NO_NEVER:
        gnc_prefs_set_float(GNC_PREFS_GROUP_GENERAL, GNC_PREF_AUTOSAVE_INTERVAL, 0);
        break;
    default: /* Including GTK_RESPONSE_DELETE_EVENT. */
        /* Wait a full interval from the response, not from the old timeout. */
        autosave_retry(book);
        break;
    }
}

static void autosave_confirm(GtkWindow *parent, QofBook *book)
{
    guint interval_mins =
        gnc_prefs_get_float(GNC_PREFS_GROUP_GENERAL, GNC_PREF_AUTOSAVE_INTERVAL);
    /* The autosave timeout has occurred, and we should show the
       explanation dialog. */
    GtkWidget *dialog =
        gtk_message_dialog_new(parent,
                               GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT,
                               GTK_MESSAGE_QUESTION,
                               GTK_BUTTONS_NONE,
                               "%s",
                               _("Save file automatically?"));

    // Set the name for this dialog so it can be easily manipulated with css
    gtk_widget_set_name (GTK_WIDGET(dialog), "gnc-id-auto-save");

    gtk_message_dialog_format_secondary_text
    (GTK_MESSAGE_DIALOG(dialog),
     ngettext("Your data file needs to be saved to your hard disk to save your changes. "
              "GnuCash has a feature to save the file automatically every %d minute, "
              "just as if you had pressed the \"Save\" button each time.\n\n"
              "You can change the time interval or turn off this feature under "
              "Edit->Preferences->General->Auto-save time interval.\n\n"
              "Should your file be saved automatically?",
              "Your data file needs to be saved to your hard disk to save your changes. "
              "GnuCash has a feature to save the file automatically every %d minutes, "
              "just as if you had pressed the \"Save\" button each time.\n\n"
              "You can change the time interval or turn off this feature under "
              "Edit->Preferences->General->Auto-save time interval.\n\n"
              "Should your file be saved automatically?",
              interval_mins),
     interval_mins);
    gtk_dialog_add_buttons(GTK_DIALOG(dialog),
                           _("_Yes, this time"), YES_THIS_TIME,
                           _("Yes, _always"), YES_ALWAYS,
                           _("No, n_ever"), NO_NEVER,
                           _("_No, not this time"), NO_NOT_THIS_TIME,
                           NULL);
    gtk_dialog_set_default_response( GTK_DIALOG(dialog), NO_NOT_THIS_TIME);

    qof_book_set_data_fin(book, AUTOSAVE_DIALOG, dialog, autosave_destroy_dialog);
    /* GTK clears transient-for before destroying the dialog with its parent.
       The parent is still alive during that synchronous destroy signal. */
    g_object_set_data(G_OBJECT(dialog), AUTOSAVE_PARENT, parent);
    g_signal_connect(dialog, "destroy", G_CALLBACK(autosave_dialog_destroyed), book);
    g_signal_connect(dialog, "response", G_CALLBACK(autosave_response), book);
    gtk_widget_show(dialog);
}


static gboolean autosave_timeout_cb(gpointer user_data)
{
    QofBook *book = user_data;
    DEBUG("autosave_timeout_cb called\n");

    if (autosave_is_current(book) && autosave_write_blocked(book))
        return G_SOURCE_CONTINUE;

    /* This is a one-shot timeout. Saving or opening the dialog may call
       back into autosave before GLib removes the source. */
    qof_book_set_data_fin(book, AUTOSAVE_SOURCE_ID, NULL, NULL);
    if (!autosave_can_save(book) || qof_book_get_data(book, AUTOSAVE_DIALOG))
        return G_SOURCE_REMOVE;

    GtkWindow *parent = autosave_find_window();
    if (!parent)
        return G_SOURCE_REMOVE;
    if (gnc_prefs_get_bool(GNC_PREFS_GROUP_GENERAL, GNC_PREF_AUTOSAVE_SHOW_EXPLANATION))
        autosave_confirm(parent, book);
    else
        autosave_save(parent);

    return G_SOURCE_REMOVE;
}

static void
autosave_remove_timer_cb([[maybe_unused]] QofBook *book,
                         [[maybe_unused]] gpointer key, gpointer user_data)
{
    guint autosave_source_id = GPOINTER_TO_UINT(user_data);
    if (autosave_source_id > 0)
        g_source_remove(autosave_source_id);
}

void gnc_autosave_remove_timer(QofBook *book)
{
    gpointer source_id = qof_book_get_data(book, AUTOSAVE_SOURCE_ID);
    if (source_id)
    {
        qof_book_set_data_fin(book, AUTOSAVE_SOURCE_ID, NULL, NULL);
        autosave_remove_timer_cb(book, AUTOSAVE_SOURCE_ID, source_id);
    }
    autosave_destroy_dialog(book, AUTOSAVE_DIALOG,
                            qof_book_get_data(book, AUTOSAVE_DIALOG));
}

static void gnc_autosave_add_timer(QofBook *book)
{
    guint interval_mins =
        gnc_prefs_get_float(GNC_PREFS_GROUP_GENERAL, GNC_PREF_AUTOSAVE_INTERVAL);

    /* Interval zero means auto-save is turned off. */
    if (interval_mins > 0 && autosave_is_current(book)
        && !qof_book_get_data(book, AUTOSAVE_PAUSED))
    {
        /* Add a new timer (timeout) that runs until the next autosave
           timeout. */
        guint autosave_source_id =
            g_timeout_add_seconds(interval_mins * 60,
                                  autosave_timeout_cb, book);
        DEBUG("Adding new auto-save timer with id %d\n", autosave_source_id);

        /* Save the event source id for a potential removal, and also
           set the callback upon book closing */
        qof_book_set_data_fin(book, AUTOSAVE_SOURCE_ID,
                              GUINT_TO_POINTER(autosave_source_id),
                              autosave_remove_timer_cb);
    }
}

gboolean gnc_autosave_pause(QofBook *book)
{
    if (qof_book_get_data(book, AUTOSAVE_PAUSED))
        return FALSE;

    gboolean pending = qof_book_get_data(book, AUTOSAVE_SOURCE_ID)
        || qof_book_get_data(book, AUTOSAVE_DIALOG);
    qof_book_set_data_fin(book, AUTOSAVE_PAUSED,
                          GINT_TO_POINTER(pending ? PAUSED_PENDING : PAUSED_IDLE), NULL);
    gnc_autosave_remove_timer(book);
    return TRUE;
}

void gnc_autosave_resume(QofBook *book, gboolean reschedule)
{
    gboolean pending = GPOINTER_TO_INT(qof_book_get_data(book, AUTOSAVE_PAUSED)) == PAUSED_PENDING;
    qof_book_set_data_fin(book, AUTOSAVE_PAUSED, NULL, NULL);
    if (reschedule && pending && autosave_is_current(book) && !qof_book_shutting_down(book)
        && !qof_book_is_readonly(book) && qof_book_session_not_saved(book) && autosave_find_window())
        gnc_autosave_add_timer(book);
}

void gnc_autosave_dirty_handler (QofBook *book, gboolean dirty)
{
    DEBUG("gnc_autosave_dirty_handler(dirty = %s)\n",
            (dirty ? "TRUE" : "FALSE"));
    if (qof_book_get_data(book, AUTOSAVE_PAUSED))
    {
        /* Remember work requested while paused, without reviving an idle timer. */
        qof_book_set_data_fin(book, AUTOSAVE_PAUSED,
                              GINT_TO_POINTER(dirty ? PAUSED_PENDING : PAUSED_IDLE), NULL);
        return;
    }
    if (!dirty)
    {
        gnc_autosave_remove_timer(book);
        return;
    }

    if (qof_book_is_readonly(book) || qof_book_shutting_down(book)
        || qof_book_get_data(book, AUTOSAVE_DIALOG))
        return;

    gnc_autosave_remove_timer(book);
    gnc_autosave_add_timer(book);
}
