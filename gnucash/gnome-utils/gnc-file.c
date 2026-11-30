/********************************************************************\
 * FileDialog.c -- file-handling utility dialogs for gnucash.       *
 *                                                                  *
 * Copyright (C) 1997 Robin D. Clark                                *
 * Copyright (C) 1998, 1999, 2000 Linas Vepstas                     *
 *                                                                  *
 * This program is free software; you can redistribute it and/or    *
 * modify it under the terms of the GNU General Public License as   *
 * published by the Free Software Foundation; either version 2 of   *
 * the License, or (at your option) any later version.              *
 *                                                                  *
 * This program is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY; without even the implied warranty of   *
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the    *
 * GNU General Public License for more details.                     *
 *                                                                  *
 * You should have received a copy of the GNU General Public License*
 * along with this program; if not, see                             *
 * <https://www.gnu.org/licenses/>                                  *
\********************************************************************/

#include <config.h>

#include <stdbool.h>
#include <gtk/gtk.h>
#include <glib/gi18n.h>
#include <errno.h>
#include <string.h>

#include "dialog-utils.h"
#include "assistant-xml-encoding.h"
#include "assistant-xml-encoding-private.h"
#include "gnc-commodity.h"
#include "gnc-component-manager.h"
#include "gnc-engine.h"
#include "Account.h"
#include "gnc-file.h"
#include "gnc-features.h"
#include "gnc-filepath-utils.h"
#include "gnc-string-utils.h"
#include "gnc-gui-query.h"
#include "gnc-hooks.h"
#include "gnc-keyring.h"
#include "dialog-userpass-private.h"
#include "gnc-splash.h"
#include "gnc-ui.h"
#include "gnc-ui-balances.h"
#include "gnc-ui-util.h"
#include "gnc-uri-utils.h"
#include "gnc-window.h"
#include "gnc-plugin-file-history.h"
#include "qof.h"
#include "Scrub.h"
#include "ScrubBudget.h"
#include "TransLog.h"
#include "gnc-session.h"
#include "gnc-state.h"
#include "gnc-autosave.h"
#include "gnc-main-window.h"
#include <gnc-sx-instance-model.h>
#include <SX-book.h>

/** GLOBALS *********************************************************/
/* This static indicates the debugging module that this .o belongs to.  */
static QofLogModule log_module = GNC_MOD_GUI;

static GNCShutdownCB shutdown_cb = NULL;
static gint save_in_progress = 0;
static guint save_requests;
static gboolean native_save_as_active;
static gboolean native_open_responding;
static gboolean open_request_active;
static gboolean recent_credentials_active;

typedef struct RecentCredentials RecentCredentials;
static gboolean recent_credentials_current (gpointer data);

void
gnc_file_save_request_enter (void)
{
    ++save_requests;
}

void
gnc_file_save_request_leave (void)
{
    --save_requests;
}

/* Distinguish a request (including nested dialogs and hooks) from I/O. */
typedef guint SaveRequest;

static void
end_save_request (SaveRequest *request G_GNUC_UNUSED)
{
    gnc_file_save_request_leave ();
}

G_DEFINE_AUTO_CLEANUP_CLEAR_FUNC (SaveRequest, end_save_request)

gboolean
gnc_file_save_request_active (void)
{
    return save_requests != 0 || gnc_file_save_query_active () || gnc_file_save_in_progress ();
}

gboolean
gnc_file_open_request_active (void)
{
    return open_request_active;
}

gboolean
gnc_file_open_request_begin (void)
{
    if (open_request_active || gnc_file_save_request_active () ||
        gnc_main_window_close_request_active () || gnc_autosave_confirmation_active ())
        return FALSE;
    open_request_active = TRUE;
    return TRUE;
}

void
gnc_file_open_request_end (void)
{
    open_request_active = FALSE;
}

typedef bool (*CharToBool)(const char*);

static bool datafile_filter (const GtkFileFilterInfo* info, CharToBool checker)
{
    return info && info->filename && checker (info->filename);
}

GList*
gnc_file_chooser_get_datafile_filters ()
{
    /* Translators: *.gnucash.*.gnucash, *.xac.*.xac are file patterns
       and must not be translated*/
    const char* datafiles = N_("Datafiles only (*.gnucash, *.xac)");
    const char* backups = N_("Backups only (*.gnucash.*.gnucash, *.xac.*.xac)");
    GList* rv = NULL;

    GtkFileFilter *filter = gtk_file_filter_new ();
    gtk_file_filter_set_name (filter, _(datafiles));
    gtk_file_filter_add_custom (filter, GTK_FILE_FILTER_FILENAME,
                                (GtkFileFilterFunc)datafile_filter,
                                gnc_filename_is_datafile, NULL);
    rv = g_list_prepend (rv, filter);

    filter = gtk_file_filter_new ();
    gtk_file_filter_set_name (filter, _(backups));
    gtk_file_filter_add_custom (filter, GTK_FILE_FILTER_FILENAME,
                                (GtkFileFilterFunc)datafile_filter,
                                gnc_filename_is_backup, NULL);
    rv = g_list_prepend (rv, filter);

    return g_list_reverse (rv);
}

void
gnc_file_chooser_add_filters (GtkFileChooser* file_box, GList *filters)
{
    g_return_if_fail (GTK_IS_WIDGET (file_box));
    if (filters == NULL) return;

    for (GList* node = filters; node; node = node->next)
        gtk_file_chooser_add_filter (file_box, GTK_FILE_FILTER (node->data));

    GtkFileFilter* all_filter = gtk_file_filter_new();
    gtk_file_filter_set_name (all_filter, _("All files"));
    gtk_file_filter_add_pattern (all_filter, "*");
    gtk_file_chooser_add_filter (file_box, all_filter);

    /* preselect the first filter */
    gtk_file_chooser_set_filter (file_box, filters->data);
    g_list_free (filters);
}

static GtkWidget *
create_file_chooser (GtkWindow *parent,
                     const char *title,
                     GList *filters,
                     const char *starting_dir,
                     GNCFileDialogType type,
                     gboolean multi)
{
    GtkWidget *file_box;
    gchar * okbutton = NULL;
    const gchar *ok_icon = NULL;
    GtkFileChooserAction action = GTK_FILE_CHOOSER_ACTION_OPEN;

    switch (type)
    {
    case GNC_FILE_DIALOG_OPEN:
        action = GTK_FILE_CHOOSER_ACTION_OPEN;
        okbutton = _("_Open");
        if (title == NULL)
            title = _("Open");
        break;
    case GNC_FILE_DIALOG_IMPORT:
        action = GTK_FILE_CHOOSER_ACTION_OPEN;
        okbutton = _("_Import");
        if (title == NULL)
            title = _("Import");
        break;
    case GNC_FILE_DIALOG_SAVE:
        action = GTK_FILE_CHOOSER_ACTION_SAVE;
        okbutton = _("_Save");
        if (title == NULL)
            title = _("Save");
        break;
    case GNC_FILE_DIALOG_EXPORT:
        action = GTK_FILE_CHOOSER_ACTION_SAVE;
        okbutton = _("_Export");
        ok_icon = "go-next";
        if (title == NULL)
            title = _("Export");
        break;

    }

    file_box = gtk_file_chooser_dialog_new(
                   title,
                   parent,
                   action,
                   _("_Cancel"), GTK_RESPONSE_CANCEL,
                   NULL);
    gtk_widget_set_name (file_box, "gnc-id-file");
    if (multi)
        gtk_file_chooser_set_select_multiple (GTK_FILE_CHOOSER (file_box), TRUE);

    if (ok_icon)
        gnc_gtk_dialog_add_button(file_box, okbutton, ok_icon, GTK_RESPONSE_ACCEPT);
    else
        gtk_dialog_add_button(GTK_DIALOG(file_box),
                              okbutton, GTK_RESPONSE_ACCEPT);

    if (starting_dir)
        gtk_file_chooser_set_current_folder(GTK_FILE_CHOOSER (file_box),
                                            starting_dir);

    gtk_window_set_modal(GTK_WINDOW(file_box), TRUE);

    if (filters != NULL)
        gnc_file_chooser_add_filters (GTK_FILE_CHOOSER (file_box), filters);

    return file_box;
}

static char *
get_file_chooser_selection (GtkFileChooser *chooser)
{
    /* Preserve remote URIs and return native paths for local files. */
    char *uri = gtk_file_chooser_get_uri (chooser);
    if (uri && g_str_has_prefix (uri, "file://"))
    {
        g_free (uri);
        return gtk_file_chooser_get_filename (chooser);
    }
    return uri;
}

/********************************************************************\
 * gnc_file_dialog                                                  *
 *   Pops up a file selection dialog (either a "Save As" or an      *
 *   "Open"), and returns the name of the file the user selected.   *
 *   (This function does not return until the user selects a file   *
 *   or presses "Cancel" or the window manager destroy button)      *
 *                                                                  *
 * Args:   title        - the title of the window                   *
 *         filters      - list of GtkFileFilters to use, will be    *
 *                        freed automatically                       *
 *         default_dir  - start the chooser in this directory       *
 *         type         - what type of dialog (open, save, etc.)    *
 * Return: containing the name of the file the user selected        *
 \********************************************************************/
static char *
run_file_dialog (GtkWindow *parent, const char *title, GList *filters,
                 const char *starting_dir, GNCFileDialogType type,
                 gboolean destroy_with_parent)
{
    GtkWidget *chooser = create_file_chooser (parent, title, filters, starting_dir, type, FALSE);
    if (destroy_with_parent)
        gtk_window_set_destroy_with_parent (GTK_WINDOW (chooser), TRUE);
    g_autoptr(GtkWidget) hold_chooser = g_object_ref (chooser);
    char *file_name = NULL;
    if (gtk_dialog_run (GTK_DIALOG (chooser)) == GTK_RESPONSE_ACCEPT &&
        gtk_widget_get_visible (chooser))
        file_name = get_file_chooser_selection (GTK_FILE_CHOOSER (chooser));
    gtk_widget_destroy (chooser);
    return file_name;
}

char *
gnc_file_dialog (GtkWindow *parent, const char *title, GList *filters,
                 const char *starting_dir, GNCFileDialogType type)
{
    return run_file_dialog (parent, title, filters, starting_dir, type, FALSE);
}

/********************************************************************\
 * gnc_file_dialog_multi                                            *
 *   Pops up a file selection dialog (either a "Save As" or an      *
 *   "Open"), and returns the name of the files the user selected.  *
 *   Similar to gnc_file_dialog with allowing multi-file selection  *
 *                                                                  *
 * Args:   title        - the title of the window                   *
 *         filters      - list of GtkFileFilters to use, will be    *
 *                        freed automatically                       *
 *         default_dir  - start the chooser in this directory       *
 *         type         - what type of dialog (open, save, etc.)    *
 * Return: GList containing the names of the selected files         *
 \********************************************************************/

GSList *
gnc_file_dialog_multi (GtkWindow *parent,
                       const char * title,
                       GList * filters,
                       const char * starting_dir,
                       GNCFileDialogType type
                       )
{
    GtkWidget *chooser = create_file_chooser (parent, title, filters, starting_dir, type, TRUE);
    g_autoptr(GtkWidget) hold_chooser = g_object_ref (chooser);
    GSList *file_names = NULL;
    if (gtk_dialog_run (GTK_DIALOG (chooser)) == GTK_RESPONSE_ACCEPT &&
        gtk_widget_get_visible (chooser))
        file_names = gtk_file_chooser_get_filenames (GTK_FILE_CHOOSER (chooser));
    gtk_widget_destroy (chooser);
    return file_names;
}

typedef struct
{
    gboolean answered;
    gint id;
} FirstDialogResponse;

static void
remember_first_response (GtkDialog *dialog G_GNUC_UNUSED, gint response, gpointer data)
{
    FirstDialogResponse *first = data;
    if (!first->answered)
        *first = (FirstDialogResponse) { TRUE, response };
}

/* A nested loop can return the last response from a single dispatch. A
 * later response must not turn cancellation into consent. */
static gint
run_first_dialog_response (GtkWidget *dialog)
{
    /* The caller owns a reference across the nested loop. */
    FirstDialogResponse first = { FALSE, GTK_RESPONSE_NONE };
    gulong handler = g_signal_connect (dialog, "response", G_CALLBACK (remember_first_response), &first);
    gtk_dialog_run (GTK_DIALOG (dialog));
    if (g_signal_handler_is_connected (dialog, handler))
        g_signal_handler_disconnect (dialog, handler);
    return gtk_widget_get_visible (dialog) ? first.id : GTK_RESPONSE_NONE;
}

static gboolean
confirm_save_as (GtkWindow *parent, GtkButtonsType buttons, gint default_response,
                 gint accept_response, const char *message)
{
    GtkWidget *dialog = gtk_message_dialog_new (parent,
        GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT,
        GTK_MESSAGE_QUESTION, buttons, "%s", message);
    g_autoptr(GtkWidget) hold = g_object_ref (dialog);
    gtk_dialog_set_default_response (GTK_DIALOG (dialog), default_response);
    gint response = run_first_dialog_response (dialog);
    gtk_widget_destroy (dialog);
    return response == accept_response;
}

static gboolean
show_session_error_internal (GtkWindow *parent,
                             QofBackendError io_error,
                             const char *newfile,
                             GNCFileDialogType type,
                             gboolean native_save_as,
                             RecentCredentials *request)
{
    GtkWidget *dialog;
    gboolean uh_oh = TRUE;
    const char *fmt, *label;
    gchar *displayname;
    gint response;

    if (NULL == newfile)
    {
        displayname = g_strdup(_("(null)"));
    }
    else if (!gnc_uri_targets_local_fs (newfile)) /* Hide the db password in error messages */
        displayname = gnc_uri_normalize_uri ( newfile, FALSE);
    else
    {
        /* Strip the protocol from the file name and ensure absolute filename. */
        char *uri = gnc_uri_normalize_uri(newfile, FALSE);
        displayname = gnc_uri_get_path(uri);
        g_free(uri);
    }

    switch (io_error)
    {
    case ERR_BACKEND_NO_ERR:
        uh_oh = FALSE;
        break;

    case ERR_BACKEND_NO_HANDLER:
        fmt = _("No suitable backend was found for %s.");
        gnc_error_dialog(parent, fmt, displayname);
        break;

    case ERR_BACKEND_NO_BACKEND:
        fmt = _("The URL %s is not supported by this version of GnuCash.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_BAD_URL:
        fmt = _("Can't parse the URL %s.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_CANT_CONNECT:
        fmt = _("Can't connect to %s. "
                "The host, username or password were incorrect.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_CONN_LOST:
        fmt = _("Can't connect to %s. "
                "Connection was lost, unable to send data.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_TOO_NEW:
        fmt = _("This file/URL appears to be from a newer version "
                "of GnuCash. You must upgrade your version of GnuCash "
                "to work with this data.");
        gnc_error_dialog (parent, "%s", fmt);
        break;

    case ERR_BACKEND_NO_SUCH_DB:
        fmt = _("The database %s doesn't seem to exist. "
                "Do you want to create it?");
        if (gnc_verify_dialog (parent, TRUE, fmt, displayname))
        {
            uh_oh = FALSE;
        }
        break;

    case ERR_BACKEND_LOCKED:
    {
        switch (type)
        {
        case GNC_FILE_DIALOG_OPEN:
        default:
            label = _("Open");
            fmt = _("GnuCash could not obtain the lock for %s. "
                    "That database may be in use by another user, "
                    "in which case you should not open the database. "
                    "Do you want to proceed with opening the database?");
            break;

        case GNC_FILE_DIALOG_IMPORT:
            label = _("Import");
            fmt = _("GnuCash could not obtain the lock for %s. "
                    "That database may be in use by another user, "
                    "in which case you should not import the database. "
                    "Do you want to proceed with importing the database?");
            break;

        case GNC_FILE_DIALOG_SAVE:
            label = _("Save");
            fmt = _("GnuCash could not obtain the lock for %s. "
                    "That database may be in use by another user, "
                    "in which case you should not save the database. "
                    "Do you want to proceed with saving the database?");
            break;

        case GNC_FILE_DIALOG_EXPORT:
            label = _("Export");
            fmt = _("GnuCash could not obtain the lock for %s. "
                    "That database may be in use by another user, "
                    "in which case you should not export the database. "
                    "Do you want to proceed with exporting the database?");
            break;
        }

        dialog = gtk_message_dialog_new(parent,
                                        GTK_DIALOG_DESTROY_WITH_PARENT,
                                        GTK_MESSAGE_QUESTION,
                                        GTK_BUTTONS_NONE,
                                        fmt,
                                        displayname);
        gtk_dialog_add_buttons(GTK_DIALOG(dialog),
                               _("_Cancel"), GTK_RESPONSE_CANCEL,
                               label, GTK_RESPONSE_YES,
                               NULL);
        if (!parent)
            gtk_window_set_skip_taskbar_hint(GTK_WINDOW(dialog), FALSE);
        g_autoptr(GtkWidget) hold_dialog = g_object_ref (dialog);
        response = native_save_as ? run_first_dialog_response (dialog) : gtk_dialog_run (GTK_DIALOG (dialog));
        gtk_widget_destroy(dialog);
        uh_oh = (response != GTK_RESPONSE_YES);
        break;
    }

    case ERR_BACKEND_READONLY:
        fmt = _("GnuCash could not write to %s. "
                "That database may be on a read-only file system, "
                "you may not have write permission for the directory "
                "or your anti-virus software is preventing this action.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_DATA_CORRUPT:
        fmt = _("The file/URL %s "
                "does not contain GnuCash data or the data is corrupt.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_SERVER_ERR:
        fmt = _("The server at URL %s "
                "experienced an error or encountered bad or corrupt data.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_PERM:
        fmt = _("You do not have permission to access %s.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_BACKEND_MISC:
        fmt = _("An error occurred while processing %s.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_FILEIO_FILE_BAD_READ:
        fmt = _("There was an error reading the file. "
                "Do you want to continue?");
        if (gnc_verify_dialog (parent, TRUE, "%s", fmt))
        {
            uh_oh = FALSE;
        }
        break;

    case ERR_FILEIO_PARSE_ERROR:
        fmt = _("There was an error parsing the file %s.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_FILEIO_FILE_EMPTY:
        fmt = _("The file %s is empty.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_FILEIO_FILE_NOT_FOUND:
        if (type == GNC_FILE_DIALOG_SAVE)
        {
            uh_oh = FALSE;
        }
        else
        {
            if (gnc_history_test_for_file (displayname))
            {
                fmt = _("The file/URI %s could not be found.\n\nThe file is in the history list, do you want to remove it?");
                /* The dialog destroys its widgets before returning. Teardown
                 * can itself replace the session or destroy the owner. */
                if (gnc_verify_dialog (parent, FALSE, fmt, displayname) &&
                    recent_credentials_current (request))
                    gnc_history_remove_file (displayname);
            }
            else
            {
                fmt = _("The file/URI %s could not be found.");
                gnc_error_dialog (parent, fmt, displayname);
            }
        }
        break;

    case ERR_FILEIO_FILE_TOO_OLD:
        fmt = _("This file is from an older version of GnuCash. "
                "Do you want to continue?");
        if (gnc_verify_dialog (parent, TRUE, "%s", fmt))
        {
            uh_oh = FALSE;
        }
        break;

    case ERR_FILEIO_UNKNOWN_FILE_TYPE:
        fmt = _("The file type of file %s is unknown.");
        gnc_error_dialog(parent, fmt, displayname);
        break;

    case ERR_FILEIO_BACKUP_ERROR:
        fmt = _("Could not make a backup of the file %s");
        gnc_error_dialog(parent, fmt, displayname);
        break;

    case ERR_FILEIO_WRITE_ERROR:
        fmt = _("Could not write to file %s. Check that you have "
                "permission to write to this file and that "
                "there is sufficient space to create it.");
        gnc_error_dialog(parent, fmt, displayname);
        break;

    case ERR_FILEIO_FILE_EACCES:
        fmt = _("No read permission to read from file %s.");
        gnc_error_dialog (parent, fmt, displayname);
        break;

    case ERR_FILEIO_RESERVED_WRITE:
        /* Translators: the first %s is a path in the filesystem,
           the second %s is PACKAGE_NAME, which by default is "GnuCash" */
        fmt = _("You attempted to save in\n%s\nor a subdirectory thereof. "
                "This is not allowed as %s reserves that directory for internal use.\n\n"
                "Please try again in a different directory.");
        gnc_error_dialog (parent, fmt, gnc_userdata_dir(), PACKAGE_NAME);
        break;

    case ERR_SQL_DB_TOO_OLD:
        fmt = _("This database is from an older version of GnuCash. "
                "Select OK to upgrade it to the current version, Cancel "
                "to mark it read-only.");

        response = gnc_ok_cancel_dialog(parent, GTK_RESPONSE_CANCEL, "%s", fmt);
        uh_oh = (response == GTK_RESPONSE_CANCEL);
        break;

    case ERR_SQL_DB_TOO_NEW:
        fmt = _("This database is from a newer version of GnuCash. "
                "This version can read it, but cannot safely save to it. "
                "It will be marked read-only until you do File->Save As, "
                "but data may be lost in writing to the old version.");
        gnc_warning_dialog (parent, "%s", fmt);
        uh_oh = TRUE;
        break;

    case ERR_SQL_DB_BUSY:
        fmt = _("The SQL database is in use by other users, "
                "and the upgrade cannot be performed until they logoff. "
                "If there are currently no other users, consult the "
                "documentation to learn how to clear out dangling login "
                "sessions.");
        gnc_error_dialog (parent, "%s", fmt);
        break;

    case ERR_SQL_BAD_DBI:

        fmt = _("The library \"libdbi\" installed on your system doesn't correctly "
                "store large numbers. This means GnuCash cannot use SQL databases "
                "correctly. Gnucash will not open or save to SQL databases until this is "
                "fixed by installing a different version of \"libdbi\". Please see "
                "https://bugs.gnucash.org/show_bug.cgi?id=611936 for more "
                "information.");

        gnc_error_dialog (parent, "%s", fmt);
        break;

    case ERR_SQL_DBI_UNTESTABLE:

        fmt = _("GnuCash could not complete a critical test for the presence of "
                "a bug in the \"libdbi\" library. This may be caused by a "
                "permissions misconfiguration of your SQL database. Please see "
                "https://bugs.gnucash.org/show_bug.cgi?id=645216 for more "
                "information.");

        gnc_error_dialog (parent, "%s", fmt);
        break;

    case ERR_FILEIO_FILE_UPGRADE:
        fmt = _("This file is from an older version of GnuCash and will be "
                "upgraded when saved by this version. You will not be able "
                "to read the saved file from the older version of Gnucash "
                "(it will report an \"error parsing the file\"). If you wish "
                "to preserve the old version, exit without saving.");
        gnc_warning_dialog (parent, "%s", fmt);
        uh_oh = FALSE;
        break;

    default:
        PERR("FIXME: Unhandled error %d", io_error);
        fmt = _("An unknown I/O error (%d) occurred.");
        gnc_error_dialog (parent, fmt, io_error);
        break;
    }

    g_free (displayname);
    return uh_oh;
}

gboolean
show_session_error (GtkWindow *parent, QofBackendError io_error,
                    const char *newfile, GNCFileDialogType type)
{
    return show_session_error_internal (parent, io_error, newfile, type, FALSE, NULL);
}

static void
gnc_add_history (QofSession * session)
{
    const gchar *url;
    char *file;

    if (!session) return;

    url = qof_session_get_url ( session );
    if ( !strlen (url) )
        return;

    if (gnc_uri_targets_local_fs (url))
        file = gnc_uri_get_path ( url );
    else
        file = gnc_uri_normalize_uri ( url, FALSE ); /* Note that the password is not saved in history ! */

    gnc_history_add_file (file);
    g_free (file);
}

static void
gnc_book_opened (void)
{
    gnc_hook_run(HOOK_BOOK_OPENED, gnc_get_current_session());
}

static void
new_book (GtkWindow *parent, gboolean in_open_request)
{
    QofSession *session;

    /* If user attempts to start a new session before saving results of
     * the last one, prompt them to clean up their act. */
    if (!gnc_file_query_save (parent, TRUE) ||
        gnc_main_window_close_request_active () ||
        (!in_open_request && gnc_file_open_request_active ()))
        return;

    if (gnc_current_session_exist())
    {
        session = gnc_get_current_session ();

        /* close any ongoing file sessions, and free the accounts.
         * disable events so we don't get spammed by redraws. */
        qof_event_suspend ();

        gnc_hook_run(HOOK_BOOK_CLOSED, session);

        gnc_close_gui_component_by_session (session);
        gnc_state_save (session);
        gnc_clear_current_session();
        qof_event_resume ();
    }

    /* start a new book */
    gnc_get_current_session ();

    gnc_hook_run(HOOK_NEW_BOOK, NULL);

    gnc_gui_refresh_all ();

    /* Call this after re-enabling events. */
    gnc_book_opened ();
}

void
gnc_file_new (GtkWindow *parent)
{
    if (gnc_file_open_request_active () || gnc_main_window_close_request_active ())
        return;

    new_book (parent, FALSE);
}

typedef struct
{
    GWeakRef book;
    GtkWindow *owner;
    gulong owner_destroy_id;
    gboolean is_query;
    /* Only delayed native Save As must still refer to its original session. */
    QofSession *native_session;
    guint64 native_generation;
    guint64 *open_generation;
} SaveQuery;

static gboolean save_query_active;

gboolean
gnc_file_save_query_active (void)
{
    return save_query_active;
}

static void
save_query_owner_destroyed (GtkWidget *owner, SaveQuery *query)
{
    g_signal_handler_disconnect (owner, query->owner_destroy_id);
    query->owner = NULL;
    if (query->native_session && gnc_window_get_progressbar_window () == GNC_WINDOW (owner))
        gnc_window_set_progressbar_window (NULL);
}

static void
clear_save_query (SaveQuery *query)
{
    if (query->owner)
        g_signal_handler_disconnect (query->owner, query->owner_destroy_id);
    g_weak_ref_clear (&query->book);
    if (query->is_query)
        save_query_active = FALSE;
}

G_DEFINE_AUTO_CLEANUP_CLEAR_FUNC (SaveQuery, clear_save_query)
G_DEFINE_AUTO_CLEANUP_CLEAR_FUNC (GWeakRef, g_weak_ref_clear)

static void
init_save_query (SaveQuery *query, GtkWindow *owner, QofBook *book)
{
    query->owner = owner;
    g_weak_ref_init (&query->book, G_OBJECT (book));
    if (owner)
        query->owner_destroy_id = g_signal_connect (owner, "destroy",
                                        G_CALLBACK (save_query_owner_destroyed), query);
}

static gboolean
query_book_is_current (GWeakRef *original_book)
{
    g_autoptr(GObject) book = g_weak_ref_get (original_book);
    return book && gnc_current_session_exist () &&
           book == G_OBJECT (qof_session_get_book (gnc_get_current_session ())) &&
           !qof_book_shutting_down (QOF_BOOK (book));
}

static gboolean
save_query_session_is_current (SaveQuery *query, const QofSession *session)
{
    return !query || (query_book_is_current (&query->book) &&
                     (!session || gnc_get_current_session () == session) &&
                      (!query->native_session ||
                       (query->native_generation == gnc_get_current_session_generation () &&
                        query->native_session == gnc_get_current_session ())) &&
                      (!query->open_generation ||
                       *query->open_generation == gnc_get_current_session_generation ()));
}

static gboolean
save_query_can_write (SaveQuery *query, const QofSession *session)
{
    return (!query || !query->owner_destroy_id || query->owner) &&
           save_query_session_is_current (query, session);
}

static gboolean save_file (GtkWindow *parent, SaveQuery *query);
static gboolean open_legacy_dialog (GtkWindow *parent);

static gboolean
query_save (GtkWindow *parent, gboolean can_cancel, guint64 *open_generation)
{
    QofBook *current_book;

    if (save_query_active)
        return FALSE;

    if (!gnc_current_session_exist())
        return TRUE;

    current_book = qof_session_get_book (gnc_get_current_session ());
    const gboolean response_driven = native_open_responding || open_generation;
    if (!response_driven)
        gnc_autosave_remove_timer (current_book);
    /* Save As can transfer the book. The owner can be destroyed while
       its GObject is still referenced. Do not keep either alive here. */
    g_auto(SaveQuery) query = { .is_query = TRUE, .open_generation = open_generation };
    init_save_query (&query, parent, current_book);
    save_query_active = TRUE;

    /* If user wants to mess around before finishing business with
     * the old file, give him a chance to figure out what's up.
     * Pose the question as a "while" loop, so that if user screws
     * up the file-selection dialog, we don't blow him out of the water;
     * instead, give them another chance to say "no" to the verify box.
     */
    while (save_query_can_write (&query, NULL) && qof_book_session_not_saved (current_book))
    {
        GtkWidget *dialog;
        gint response;
        const char *title = _("Save changes to the file?");
        /* This should be the same message as in gnc-main-window.c */
        time64 oldest_change;
        gint minutes;

        dialog = gtk_message_dialog_new(parent,
                                        GTK_DIALOG_DESTROY_WITH_PARENT,
                                        GTK_MESSAGE_QUESTION,
                                        GTK_BUTTONS_NONE,
                                        "%s", title);
        oldest_change = qof_book_get_session_dirty_time(current_book);
        minutes = (gnc_time (NULL) - oldest_change) / 60 + 1;
        gtk_message_dialog_format_secondary_text(GTK_MESSAGE_DIALOG(dialog),
                ngettext("If you don't save, changes from the past %d minute will be discarded.",
                         "If you don't save, changes from the past %d minutes will be discarded.",
                         minutes), minutes);
        gtk_dialog_add_button(GTK_DIALOG(dialog),
                              _("Continue _Without Saving"), GTK_RESPONSE_OK);

        if (can_cancel)
            gtk_dialog_add_button(GTK_DIALOG(dialog),
                                  _("_Cancel"), GTK_RESPONSE_CANCEL);
        gtk_dialog_add_button(GTK_DIALOG(dialog),
                              _("_Save"), GTK_RESPONSE_YES);

        gtk_dialog_set_default_response(GTK_DIALOG(dialog), GTK_RESPONSE_YES);

        g_autoptr(GtkWidget) hold_dialog = g_object_ref (dialog);
        response = response_driven ? run_first_dialog_response (dialog) : gtk_dialog_run (GTK_DIALOG (dialog));
        gtk_widget_destroy(dialog);

        if (!save_query_can_write (&query, NULL))
            return FALSE;

        switch (response)
        {
        case GTK_RESPONSE_YES:
        {
            gboolean saved = save_file (parent, &query);
            if (!save_query_session_is_current (&query, NULL))
                return FALSE;
            /* A migrated Open must not continue after an unsuccessful Save
             * even if the backend cleared the dirty flag. */
            if (!saved && response_driven)
                qof_book_mark_session_dirty (current_book);
            /* Go check the loop condition. */
            break;
        }

        case GTK_RESPONSE_CANCEL:
        default:
            if (can_cancel || response == GTK_RESPONSE_NONE)
                return FALSE;
            /* No cancel function available. */
            /* Fall through */

        case GTK_RESPONSE_OK:
            /* Keep the discarded changes out of autosave while the caller
             * still has the original book open (e.g. in the Open chooser). */
            gnc_autosave_remove_timer (current_book);
            return TRUE;
        }
    }

    return save_query_can_write (&query, NULL);
}

gboolean
gnc_file_query_save (GtkWindow *parent, gboolean can_cancel)
{
    return query_save (parent, can_cancel, NULL);
}



static char*
get_account_sep_warning (QofBook *book)
{
    const char *sep = gnc_get_account_separator_string ();
    GList *violation_accts = gnc_account_list_name_violations (book, sep);
    if (!violation_accts)
        return NULL;

    gchar *rv = gnc_account_name_violations_errmsg (sep, violation_accts);
    g_list_free_full (violation_accts, g_free);
    return rv;
}

/* private utilities for file open; done in two stages */

#define RESPONSE_NEW 1
#define RESPONSE_OPEN 2
#define RESPONSE_QUIT 3
#define RESPONSE_READONLY 4
#define RESPONSE_FILE 5

/* This function is called after loading datafile. It's meant to
   collect all scrubbing routines. */
static void
run_post_load_scrubs (GtkWindow *parent, QofBook *book)
{
    const char *budget_warning =
        _("This book has budgets. The internal representation of "
          "budget amounts no longer depends on the Reverse Balanced "
          "Accounts preference. Please review the budgets and amend "
          "signs if necessary.");

    GList *infos = NULL;

    qof_event_suspend();

    /* If feature GNC_FEATURE_BUDGET_UNREVERSED is not set, and there
       are budgets, fix signs */
    if (gnc_maybe_scrub_all_budget_signs (book))
        infos = g_list_prepend (infos, g_strdup (budget_warning));

    // Fix account color slots being set to 'Not Set', should run once on a book
    xaccAccountScrubColorNotSet (book);

    /* Check for account names that may contain the current separator character
     * and inform the user if there are any */
    char *sep_warning = get_account_sep_warning (book);
    if (sep_warning)
        infos = g_list_prepend (infos, sep_warning);

    qof_event_resume();

    if (!infos)
        return;

    const char *header = N_("The following are noted in this file:");
    infos = g_list_reverse (infos);
    infos = g_list_prepend (infos, g_strdup (_(header)));
    char *final = gnc_g_list_stringjoin (infos, "\n\n• ");
    gnc_info_dialog (parent, "%s", final);

    g_free (final);
    g_list_free_full (infos, g_free);
}

struct RecentCredentials
{
    GtkWindow *owner;
    guint64 generation;
    gulong destroy_id;
    char *scheme, *host, *path;
    gint32 port;
    GWeakRef book;
    gboolean had_book;
    gboolean loading;
    gboolean quit;
};

static gboolean
recent_credentials_current (gpointer data)
{
    RecentCredentials *request = data;
    if (!request)
        return TRUE;
    return request->owner && !gtk_widget_in_destruction (GTK_WIDGET (request->owner)) &&
           !gnc_file_save_request_active () && !gnc_main_window_close_request_active () &&
           !gnc_main_window_is_quitting (GNC_MAIN_WINDOW (request->owner)) &&
           request->generation == gnc_get_current_session_generation () &&
           (request->loading || (request->had_book ? query_book_is_current (&request->book)
                                                   : !gnc_current_session_exist ()));
}

/* Lock recovery has already passed the save gate and vacated the slot.
 * Adopt only the generation this recovery installs, never a hook's successor. */
static void
recent_recovery_new_book (RecentCredentials *request)
{
    if (!recent_credentials_current (request))
        return;

    QofSession *session = gnc_get_current_session ();
    ++request->generation;
    gnc_hook_run (HOOK_NEW_BOOK, NULL);
    if (!recent_credentials_current (request))
        return;

    gnc_gui_refresh_all ();
    if (recent_credentials_current (request))
        gnc_hook_run (HOOK_BOOK_OPENED, session);
}

typedef struct
{
    const char *username;
    const char *password;
} RecentLogin;

static gboolean
gnc_post_file_open (GtkWindow *parent, const char *filename, gboolean is_readonly,
                    RecentCredentials *request, const RecentLogin *login)
{
    QofSession *new_session = NULL;
    gboolean uh_oh = FALSE;
    gboolean closed_book = FALSE;
    g_autofree char *replacement_filename = NULL;
    g_autofree char *normalized = NULL;
    const char *newfile;
    QofBackendError io_err = ERR_BACKEND_NO_ERR;

    g_autofree gchar *scheme = NULL;
    g_autofree gchar *hostname = NULL;
    g_autofree gchar *username = NULL;
    g_autofree gchar *password = NULL;
    g_autofree gchar *path = NULL;
    gint32 port = 0;

    ENTER ("Open selected file");
RESTART:
    if (!filename || !*filename || !recent_credentials_current (request)) return FALSE;
    g_clear_pointer (&normalized, g_free);
    g_clear_pointer (&scheme, g_free);
    g_clear_pointer (&hostname, g_free);
    g_clear_pointer (&username, g_free);
    g_clear_pointer (&password, g_free);
    g_clear_pointer (&path, g_free);

    /* Convert user input into a normalized uri
     * Note that the normalized uri for internal use can have a password */
    /* The approved Recent URI is already normalized. Keep authorization and
     * the actual credentials separate: formatting omits an empty password. */
    if (!login)
        normalized = gnc_uri_normalize_uri (filename, TRUE);
    newfile = login ? filename : normalized;
    if (!newfile)
    {
        show_session_error_internal (parent, ERR_FILEIO_FILE_NOT_FOUND, filename,
                                     GNC_FILE_DIALOG_OPEN, FALSE, request);
        return FALSE;
    }

    if (!login)
        gnc_uri_get_components (newfile, &scheme, &hostname,
                                &port, &username, &password, &path);

    /* If the file to open is a database, and no password was given,
     * attempt to look it up in a keyring. If that fails the keyring
     * function will ask the user to enter a password. The user can
     * cancel this dialog, in which case the open file action will be
     * abandoned.
     * Note newfile is normalized uri so we can safely call
     * gnc_uri_is_file_scheme on it.
     */
    if (!login && !gnc_uri_is_file_scheme (scheme) && !password)
    {
        if (request || !gnc_keyring_get_password (NULL, scheme, hostname, port,
                                                  path, &username, &password))
            return FALSE;

        /* Got password. Recreate the uri to use internally. */
        g_free (normalized);
        normalized = gnc_uri_create_uri (scheme, hostname, port, username, password, path);
        newfile = normalized;
    }

    /* For file based uri's, remember the directory as the default. */
    if (!login && gnc_uri_is_file_scheme (scheme))
    {
        gchar *default_dir = g_path_get_dirname(path);
        gnc_set_default_directory (GNC_PREFS_GROUP_OPEN_SAVE, default_dir);
        g_free(default_dir);
    }

    /* disable events while moving over to the new set of accounts;
     * the mass deletion of accounts and transactions during
     * switchover would otherwise cause excessive redraws. */
    qof_event_suspend ();

    /* Change the mouse to a busy cursor */
    gnc_set_busy_cursor (NULL, TRUE);

    /* -------------- BEGIN CORE SESSION CODE ------------- */
    /* -- this code is almost identical in FileOpen and FileSaveAs -- */
    if (!recent_credentials_current (request))
        goto abandon_open;
    if (gnc_current_session_exist ())
    {
        QofSession *current_session = gnc_get_current_session ();
        if (request)
            gnc_main_window_set_book_switch_owner (GNC_MAIN_WINDOW (parent));
        gnc_hook_run (HOOK_BOOK_CLOSED, current_session);
        if (!recent_credentials_current (request))
            goto abandon_open;
        gnc_close_gui_component_by_session (current_session);
        if (!recent_credentials_current (request))
            goto abandon_open;
        gnc_state_save (current_session);
        if (!recent_credentials_current (request))
            goto abandon_open;
        if (request)
        {
            /* A secondary window's final page can close from forced book
             * events. Keep the initiating window through this handoff, but
             * never overwrite a slot installed by a callback. */
            current_session = gnc_steal_current_session ();
            ++request->generation;
            closed_book = TRUE;
            xaccLogDisable ();
            qof_session_destroy (current_session);
            xaccLogEnable ();
            gnc_main_window_set_book_switch_owner (NULL);
        }
        else
            gnc_clear_current_session ();
        if (!recent_credentials_current (request))
            goto abandon_open;
    }

    /* load the accounts from the users datafile */
    /* but first, check to make sure we've got a session going. */
    new_session = qof_session_new (qof_book_new());

    // Begin the new session. If we are in read-only mode, ignore the locks.
    if (!recent_credentials_current (request))
        goto abandon_open;
    qof_session_begin (new_session, newfile,
                       is_readonly ? SESSION_READ_ONLY : SESSION_NORMAL_OPEN);
    if (!recent_credentials_current (request))
        goto abandon_open;
    io_err = qof_session_get_error (new_session);

    if (ERR_BACKEND_BAD_URL == io_err)
    {
        if (!request)
        {
            /* Keep the legacy blocking restart separate from guarded cleanup. */
            gchar *directory;
            show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_OPEN);
            if (g_file_test (filename, G_FILE_TEST_IS_DIR))
                directory = g_strdup (filename);
            else
                directory = gnc_get_default_directory (GNC_PREFS_GROUP_OPEN_SAVE);

            g_clear_pointer (&replacement_filename, g_free);
            replacement_filename = gnc_file_dialog (parent, NULL, NULL, directory,
                                                    GNC_FILE_DIALOG_OPEN);
            filename = replacement_filename;
            /* Suppress trying to save the empty session. */
            qof_book_mark_session_saved (qof_session_get_book (new_session));
            qof_session_destroy (new_session);
            new_session = NULL;
            g_free (directory);
            goto RESTART;
        }

        g_autofree gchar *directory = NULL;
        show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_OPEN);
        if (!recent_credentials_current (request))
            goto abandon_open;
        if (g_file_test (filename, G_FILE_TEST_IS_DIR))
            directory = g_strdup (filename);
        else
            directory = gnc_get_default_directory (GNC_PREFS_GROUP_OPEN_SAVE);

        g_clear_pointer (&replacement_filename, g_free);
        replacement_filename = run_file_dialog (parent, NULL, NULL, directory,
                                                GNC_FILE_DIALOG_OPEN, TRUE);
        filename = replacement_filename;
        login = NULL;
        /* Suppress trying to save the empty session. */
        qof_book_mark_session_saved (qof_session_get_book (new_session));
        if (!filename || !recent_credentials_current (request))
            goto abandon_open;
        g_clear_pointer (&new_session, qof_session_destroy);
        if (!recent_credentials_current (request))
            goto abandon_open;
        gnc_unset_busy_cursor (NULL);
        qof_event_resume ();
        goto RESTART;
    }
    /* if file appears to be locked, ask the user ... */
    else if (ERR_BACKEND_LOCKED == io_err || ERR_BACKEND_READONLY == io_err)
    {
        GtkWidget *dialog;
        gchar *displayname = NULL;

        char *fmt1 = _("GnuCash could not obtain the lock for %s.");
        char *fmt2 = ((ERR_BACKEND_LOCKED == io_err) ?
                      _("That database may be in use by another user, "
                        "in which case you should not open the database. "
                        "What would you like to do?") :
                      _("That database may be on a read-only file system, "
                        "you may not have write permission for the directory, "
                        "or your anti-virus software is preventing this action. "
                        "If you proceed you may not be able to save any changes. "
                        "What would you like to do?")
                     );
        int rc;

        /* Hide the db password and local filesystem schemes in error messages */
        if (!gnc_uri_is_file_uri (newfile))
            displayname = gnc_uri_normalize_uri ( newfile, FALSE);
        else
            displayname = gnc_uri_get_path (newfile);

        dialog = gtk_message_dialog_new(parent,
                                        request ? GTK_DIALOG_DESTROY_WITH_PARENT : 0,
                                        GTK_MESSAGE_WARNING,
                                        GTK_BUTTONS_NONE,
                                        fmt1, displayname);
        gtk_message_dialog_format_secondary_text(GTK_MESSAGE_DIALOG(dialog),
                "%s", fmt2);
        gtk_window_set_skip_taskbar_hint(GTK_WINDOW(dialog), FALSE);

        gnc_gtk_dialog_add_button(dialog, _("Open _Read-Only"),
                                  "emblem-readonly", RESPONSE_READONLY);

        gnc_gtk_dialog_add_button(dialog, _("Create _New File"),
                                  "document-new-symbolic", RESPONSE_NEW);

        gnc_gtk_dialog_add_button(dialog, _("Open _Anyway"),
                                  "document-open-symbolic", RESPONSE_OPEN);

        gnc_gtk_dialog_add_button(dialog, _("Open _Folder"),
                                  "folder-open-symbolic", RESPONSE_FILE);

        if (shutdown_cb)
        {
            gtk_dialog_add_button(GTK_DIALOG(dialog),
                                  _("_Quit"), RESPONSE_QUIT);
            gtk_dialog_set_default_response (GTK_DIALOG(dialog), RESPONSE_QUIT);
        }
        else
            gtk_dialog_set_default_response (GTK_DIALOG(dialog), RESPONSE_FILE);

        g_autoptr(GtkWidget) hold_dialog = request ? g_object_ref (dialog) : NULL;
        rc = gtk_dialog_run(GTK_DIALOG(dialog));
        gtk_widget_destroy(dialog);
        g_free (displayname);
        if (!recent_credentials_current (request) || (request && rc == GTK_RESPONSE_NONE))
            goto abandon_open;

        if (rc == GTK_RESPONSE_DELETE_EVENT)
        {
            rc = shutdown_cb ? RESPONSE_QUIT : RESPONSE_FILE;
        }
        switch (rc)
        {
        case RESPONSE_QUIT:
            if (request)
            {
                request->quit = TRUE;
                goto abandon_open;
            }
            if (shutdown_cb)
                shutdown_cb(0);
            g_assert(1);
            break;
        case RESPONSE_READONLY:
            is_readonly = TRUE;
            /* user told us to open readonly. We do ignore locks (just as before), but now also force the opening. */
            qof_session_begin (new_session, newfile, SESSION_READ_ONLY);
            break;
        case RESPONSE_OPEN:
            /* user told us to ignore locks. So ignore them. */
            qof_session_begin (new_session, newfile, SESSION_BREAK_LOCK);
            break;
        case RESPONSE_NEW:
            /* Can't use the given file, so just create a new
             * database so that the user will get a window that
             * they can click "Exit" on.
             */
            if (request)
            {
                recent_recovery_new_book (request);
                goto abandon_open;
            }
            new_book (parent, TRUE);
            break;
        default:
            /* Can't use the given file, so open a file browser dialog
             * so they can choose a different file and get a window that
             * they can click "Exit" on.
             */
            if (request)
            {
                g_autofree char *directory = gnc_get_default_directory (GNC_PREFS_GROUP_OPEN_SAVE);
                g_clear_pointer (&new_session, qof_session_destroy);
                if (!recent_credentials_current (request))
                    goto abandon_open;
                g_clear_pointer (&replacement_filename, g_free);
                replacement_filename = run_file_dialog (parent, _("Open"),
                    gnc_file_chooser_get_datafile_filters (), directory, GNC_FILE_DIALOG_OPEN, TRUE);
                filename = replacement_filename;
                login = NULL;
                if (!filename || !recent_credentials_current (request))
                    goto abandon_open;
                gnc_unset_busy_cursor (NULL);
                qof_event_resume ();
                goto RESTART;
            }
            open_legacy_dialog (parent);
            break;
        }
    }
    /* if the database doesn't exist, ask the user ... */
    else if ((ERR_BACKEND_NO_SUCH_DB == io_err))
    {
        if (!show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_OPEN))
        {
            /* user told us to create a new database. Do it. We
                     * shouldn't have to worry about locking or clobbering,
                     * it's supposed to be new. */
            if (!recent_credentials_current (request))
                goto abandon_open;
            qof_session_begin (new_session, newfile, SESSION_NEW_STORE);
        }
    }

    if (!recent_credentials_current (request))
        goto abandon_open;
    /* Check for errors again, since above may have cleared the lock.
     * If its still locked, still, doesn't exist, still too old, then
     * don't bother with the message, just die. */
    io_err = qof_session_get_error (new_session);
    if ((ERR_BACKEND_LOCKED == io_err) ||
            (ERR_BACKEND_READONLY == io_err) ||
            (ERR_BACKEND_NO_SUCH_DB == io_err))
    {
        uh_oh = TRUE;
    }

    else
    {
        uh_oh = show_session_error_internal (parent, io_err, newfile,
                                             GNC_FILE_DIALOG_OPEN, FALSE, request);
    }

    if (!recent_credentials_current (request))
        goto abandon_open;
    if (!uh_oh)
    {
        Account *new_root;

        /* If the new "file" is a database, attempt to store the password
         * in a keyring. GnuCash itself will not save it.
         */
        if (!request && !gnc_uri_is_file_scheme (scheme))
            gnc_keyring_set_password ( scheme, hostname, port,
                                       path, username, password );

        xaccLogDisable();
        gnc_window_show_progress(_("Loading user data…"), 0.0);
        if (recent_credentials_current (request))
            qof_session_load (new_session, gnc_window_show_progress);
        gnc_window_show_progress(NULL, -1.0);
        xaccLogEnable();
        if (!recent_credentials_current (request))
            goto abandon_open;

        if (is_readonly)
        {
            // If the user chose "open read-only" above, make sure to have this
            // read-only here.
            qof_book_mark_readonly(qof_session_get_book(new_session));
        }

        /* check for i/o error, put up appropriate error dialog */
        io_err = qof_session_pop_error (new_session);

        if (io_err == ERR_FILEIO_NO_ENCODING)
        {
            gboolean converted = request ?
                gnc_xml_convert_single_file_guarded (newfile, parent, recent_credentials_current, request) :
                gnc_xml_convert_single_file (newfile);
            if (!recent_credentials_current (request))
                goto abandon_open;
            if (converted)
            {
                /* try to load once again */
                gnc_window_show_progress(_("Loading user data…"), 0.0);
                if (recent_credentials_current (request))
                    qof_session_load (new_session, gnc_window_show_progress);
                gnc_window_show_progress(NULL, -1.0);
                xaccLogEnable();
                io_err = qof_session_get_error (new_session);
            }
            else
            {
                io_err = ERR_FILEIO_PARSE_ERROR;
            }
        }

        if (!recent_credentials_current (request))
            goto abandon_open;
        uh_oh = show_session_error_internal (parent, io_err, newfile,
                                             GNC_FILE_DIALOG_OPEN, FALSE, request);
        if (!recent_credentials_current (request))
            goto abandon_open;
        /* Attempt to update the database if it's too old */
        if ( !uh_oh && io_err == ERR_SQL_DB_TOO_OLD )
        {
            gnc_window_show_progress(_("Re-saving user data…"), 0.0);
            if (!recent_credentials_current (request))
            {
                gnc_window_show_progress (NULL, -1.0);
                goto abandon_open;
            }
            qof_session_safe_save(new_session, gnc_window_show_progress);
            if (request)
                gnc_window_show_progress (NULL, -1.0);
            if (!recent_credentials_current (request))
                goto abandon_open;
            io_err = qof_session_get_error(new_session);
            uh_oh = show_session_error(parent, io_err, newfile, GNC_FILE_DIALOG_SAVE);
        }
        /* Database is either too old and couldn't (or user didn't
         * want it to) be updated or it's too new. Mark it as
         * read-only
         */
        if (uh_oh && (io_err == ERR_SQL_DB_TOO_OLD ||
                      io_err == ERR_SQL_DB_TOO_NEW))
        {
            qof_book_mark_readonly(qof_session_get_book(new_session));
            uh_oh = FALSE;
        }
        if (!recent_credentials_current (request))
            goto abandon_open;
        new_root = gnc_book_get_root_account (qof_session_get_book (new_session));
        if (uh_oh) new_root = NULL;

        /* Umm, came up empty-handed, but no error:
         * The backend forgot to set an error. So make one up. */
        if (!uh_oh && !new_root)
        {
            uh_oh = show_session_error (parent, ERR_BACKEND_MISC, newfile,
                                        GNC_FILE_DIALOG_OPEN);
        }

        /* test for unknown features. */
        if (!uh_oh)
        {
            QofBook *book = qof_session_get_book (new_session);
            gchar *msg = gnc_features_test_unknown (book);
            Account *template_root = gnc_book_get_template_root (book);

            if (msg)
            {
                uh_oh = TRUE;

                // XXX: should pull out the file name here */
                gnc_error_dialog (parent, msg, "");
                g_free (msg);
                if (!recent_credentials_current (request))
                    goto abandon_open;
            }
            if (template_root != NULL)
            {
                GList *child = NULL;
                GList *children = gnc_account_get_descendants (template_root);

                for (child = children; child; child = g_list_next (child))
                {
                    Account *acc = GNC_ACCOUNT (child->data);
                    GList *splits = xaccAccountGetSplitList (acc);
                    g_list_foreach (splits,
                                    (GFunc)gnc_sx_scrub_split_numerics, NULL);
                    g_list_free (splits);
                }
                g_list_free (children);
            }
        }
    }

    gnc_unset_busy_cursor (NULL);
    if (!recent_credentials_current (request))
        goto discard_candidate;

    /* going down -- abandon ship */
    if (uh_oh)
        goto discard_candidate;

    gnc_set_current_session (new_session);
    if (request)
    {
        ++request->generation;
        if (login)
            gnc_keyring_set_password (request->scheme, request->host, request->port,
                                      request->path, login->username, login->password);
        else if (!gnc_uri_is_file_scheme (scheme))
            gnc_keyring_set_password (scheme, hostname, port, path, username, password);
    }
    if (recent_credentials_current (request))
        gnc_add_history (new_session);
    qof_event_resume ();
    if (recent_credentials_current (request))
        gnc_gui_refresh_all ();
    if (recent_credentials_current (request))
        gnc_book_opened ();
    if (recent_credentials_current (request))
        run_post_load_scrubs (parent, gnc_get_current_book ());
    return TRUE;

abandon_open:
    if (request)
        gnc_main_window_set_book_switch_owner (NULL);
    gnc_unset_busy_cursor (NULL);
discard_candidate:
    if (new_session)
    {
        xaccLogDisable ();
        qof_session_destroy (new_session);
        xaccLogEnable ();
    }

    /* Only recover an empty slot that this load actually made vacant. A
     * stale operation must not resurrect a slot cleared by a different one. */
    if (request && request->quit && !recent_credentials_current (request))
        request->quit = FALSE;
    gboolean recover = !request || (closed_book && !gnc_current_session_exist () &&
        request->generation == gnc_get_current_session_generation () &&
        gnc_main_window_has_book_switch_survivor ());
    if (recover)
        gnc_get_current_session ();
    qof_event_resume ();
    if (recover)
        gnc_gui_refresh_all ();
    return FALSE;
}

/* Routine that pops up a file chooser dialog
 *
 * Note: this dialog is used when dbi is not enabled
 *       so the paths used in here are always file
 *       paths, never db uris.
 */
static gboolean
open_legacy_dialog (GtkWindow *parent)
{
    const gchar * newfile;
    gchar *last = NULL;
    gchar *default_dir = NULL;
    gboolean result;

    if (!gnc_file_query_save (parent, TRUE))
        return FALSE;

    if ( last && gnc_uri_targets_local_fs (last))
    {
        gchar *filepath = gnc_uri_get_path ( last );
        default_dir = g_path_get_dirname( filepath );
        g_free ( filepath );
    }
    else
        default_dir = gnc_get_default_directory(GNC_PREFS_GROUP_OPEN_SAVE);

    newfile = gnc_file_dialog (parent, _("Open"),
                               gnc_file_chooser_get_datafile_filters(),
                               default_dir, GNC_FILE_DIALOG_OPEN);
    g_free ( last );
    g_free ( default_dir );

    result = gnc_post_file_open (parent, newfile, /*is_readonly*/ FALSE, NULL, NULL);

    /* This dialogue can show up early in the startup process. If the
     * user fails to pick a file (by e.g. hitting the cancel button), we
     * might be left with a null topgroup, which leads to nastiness when
     * user goes to create their very first account. So create one. */
    gnc_get_current_session ();

    return result;
}

gboolean
gnc_file_open (GtkWindow *parent)
{
    if (!gnc_file_open_request_begin ())
        return FALSE;
    gboolean result = FALSE;
    g_autoptr(GtkWindow) owner = parent ? g_object_ref (parent) : NULL;
    if (!GNC_IS_MAIN_WINDOW (owner) || (gnc_main_window_all_finish_pending () &&
                                       gtk_widget_get_realized (GTK_WIDGET (owner))))
    {
        gnc_account_reset_convert_bayes_to_flat ();
        result = open_legacy_dialog (parent);
    }
    gnc_file_open_request_end ();
    return result;
}

gboolean
gnc_file_open_file_in_request (GtkWindow *parent, const char *newfile, gboolean open_readonly)
{
    if (!newfile) return FALSE;

    if (!gnc_file_query_save (parent, TRUE))
        return FALSE;

    /* Reset the flag that indicates the conversion of the bayes KVP
     * entries has been run */
    gnc_account_reset_convert_bayes_to_flat ();

    return gnc_post_file_open (parent, newfile, open_readonly, NULL, NULL);
}

gboolean
gnc_file_open_file (GtkWindow *parent, const char *newfile, gboolean open_readonly)
{
    if (!gnc_file_open_request_begin ())
        return FALSE;
    gboolean result = gnc_file_open_file_in_request (parent, newfile, open_readonly);
    gnc_file_open_request_end ();
    return result;
}

static void
recent_credentials_owner_destroyed (GtkWidget *owner, RecentCredentials *request)
{
    g_signal_handler_disconnect (owner, request->destroy_id);
    request->owner = NULL;
    if (gnc_window_get_progressbar_window () == GNC_WINDOW (owner))
        gnc_window_set_progressbar_window (NULL);
}

static void
finish_recent_credentials (RecentCredentials *request)
{
    if (request->owner)
        g_signal_handler_disconnect (request->owner, request->destroy_id);
    gboolean quit = request->quit;
    g_weak_ref_clear (&request->book);
    g_free (request->scheme);
    g_free (request->host);
    g_free (request->path);
    g_free (request);
    recent_credentials_active = FALSE;
    gnc_file_open_request_end ();
    if (quit && shutdown_cb)
        shutdown_cb (0);
}

static void
recent_credentials_response (const char *username, const char *password, gpointer data)
{
    RecentCredentials *request = data;
    if (username && password && recent_credentials_current (request))
    {
        g_autofree char *uri = gnc_uri_create_uri (request->scheme, request->host,
                                                 request->port, username, password, request->path);
        g_autoptr(GtkWindow) owner = g_object_ref (request->owner);
        if (uri && gnc_main_window_finish_pending (GNC_MAIN_WINDOW (owner)) &&
            recent_credentials_current (request))
        {
            gnc_window_set_progressbar_window (GNC_WINDOW (owner));
            if (query_save (owner, TRUE, &request->generation) && recent_credentials_current (request))
            {
                request->loading = TRUE;
                gnc_account_reset_convert_bayes_to_flat ();
                const RecentLogin login = {username, password};
                gnc_post_file_open (owner, uri, FALSE, request, &login);
            }
            if (gnc_window_get_progressbar_window () == GNC_WINDOW (owner))
                gnc_window_set_progressbar_window (NULL);
        }
    }
    finish_recent_credentials (request);
}

void
gnc_file_open_recent (GtkWindow *owner, const char *filename)
{
    if (!filename || !*filename || gtk_widget_in_destruction (GTK_WIDGET (owner)) ||
        !gnc_file_open_request_begin ())
        return;

    g_autoptr(GtkWindow) keep_owner = g_object_ref (owner);
    g_autofree char *scheme = NULL, *host = NULL, *username = NULL, *password = NULL, *path = NULL;
    gint32 port = 0;
    gnc_uri_get_components (filename, &scheme, &host, &port, &username, &password, &path);
    if (gnc_uri_is_file_scheme (scheme) || !host || !*host || password)
    {
        /* Local files and URIs that already supply credentials keep the
         * existing Recent open path. */
        if (gnc_main_window_finish_pending (GNC_MAIN_WINDOW (owner)) &&
            gtk_widget_get_realized (GTK_WIDGET (owner)))
        {
            gnc_window_set_progressbar_window (GNC_WINDOW (owner));
            gnc_file_open_file_in_request (owner, filename, FALSE);
            gnc_window_set_progressbar_window (NULL);
        }
        gnc_file_open_request_end ();
        return;
    }

    RecentCredentials *request = g_new0 (RecentCredentials, 1);
    request->owner = owner;
    request->destroy_id = g_signal_connect (owner, "destroy",
                                      G_CALLBACK (recent_credentials_owner_destroyed), request);
    request->generation = gnc_get_current_session_generation ();
    request->had_book = gnc_current_session_exist ();
    g_weak_ref_init (&request->book, request->had_book ? G_OBJECT (gnc_get_current_book ()) : NULL);
    request->scheme = g_steal_pointer (&scheme);
    request->host = g_steal_pointer (&host);
    request->path = g_steal_pointer (&path);
    request->port = port;
    recent_credentials_active = TRUE;

    /* The legacy keyring getter may store and clear entries even on a miss.
     * Do not call it while asking for permission to open the selected book. */
    password = gnc_keyring_lookup_password (request->scheme, request->host, port,
                                           request->path, username);
    if (!recent_credentials_current (request))
        finish_recent_credentials (request);
    else if (password)
        recent_credentials_response (username, password, request);
    else
    {
        g_autofree char *target = gnc_uri_create_uri (request->scheme, request->host, port,
                                                     NULL, NULL, request->path);
        /* Translators: %s is the address of a database. */
        g_autofree char *heading = g_strdup_printf (_("Enter a user name and password to connect to: %s"), target);
        if (!gnc_get_username_password_async (owner, heading, username, recent_credentials_current,
                                              recent_credentials_response, request))
            finish_recent_credentials (request);
    }
}

typedef struct
{
    GtkWindow *parent;
    gulong parent_destroy_handler;
    GWeakRef book;
    QofSession *session;
    guint64 generation;
} NativeOpenRequest;

static GtkWidget *native_open_dialog;

static void
native_open_request_free (gpointer data)
{
    NativeOpenRequest *request = data;
    if (request->parent)
        g_signal_handler_disconnect (request->parent, request->parent_destroy_handler);
    g_weak_ref_clear (&request->book);
    g_free (request);
}

static void
native_open_parent_destroyed (GtkWidget *parent, NativeOpenRequest *request)
{
    g_signal_handler_disconnect (parent, request->parent_destroy_handler);
    request->parent = NULL;
    if (gnc_window_get_progressbar_window () == GNC_WINDOW (parent))
        gnc_window_set_progressbar_window (NULL);
}

static gboolean
native_open_is_current (NativeOpenRequest *request)
{
    return request->parent &&
           !gnc_main_window_is_quitting (GNC_MAIN_WINDOW (request->parent)) &&
           !gnc_main_window_close_request_active () && !gnc_file_save_request_active () &&
           query_book_is_current (&request->book) && request->session == gnc_get_current_session () &&
           request->generation == gnc_get_current_session_generation ();
}

static void
native_open_destroyed (GtkWidget *dialog, gpointer unused G_GNUC_UNUSED)
{
    if (dialog != native_open_dialog)
        return;
    native_open_dialog = NULL;
    if (!native_open_responding)
        gnc_file_open_request_end ();
}

static void
native_open_response (GtkDialog *dialog, gint response, NativeOpenRequest *request)
{
    if (GTK_WIDGET (dialog) != native_open_dialog || native_open_responding)
        return;

    native_open_responding = TRUE;
    g_autoptr(GtkDialog) keep_dialog = g_object_ref (dialog);
    g_autofree char *filename = response == GTK_RESPONSE_ACCEPT ?
        get_file_chooser_selection (GTK_FILE_CHOOSER (dialog)) : NULL;
    gtk_widget_destroy (GTK_WIDGET (dialog));

    if (filename && native_open_is_current (request) &&
        gnc_main_window_all_finish_pending () && native_open_is_current (request))
    {
        g_autoptr(GtkWindow) parent = g_object_ref (request->parent);
        gnc_window_set_progressbar_window (GNC_WINDOW (parent));
        gnc_file_open_file_in_request (parent, filename, FALSE);
        gnc_window_set_progressbar_window (NULL);
    }
    native_open_responding = FALSE;
    gnc_file_open_request_end ();
}

void
gnc_file_open_dialog (GtkWindow *parent)
{
    g_return_if_fail (GNC_IS_MAIN_WINDOW (parent));
    if (gnc_main_window_is_quitting (GNC_MAIN_WINDOW (parent)) ||
        !gnc_file_open_request_begin ())
        return;

    NativeOpenRequest *request = g_new (NativeOpenRequest, 1);
    request->parent = parent;
    g_weak_ref_init (&request->book, G_OBJECT (gnc_get_current_book ()));
    request->session = gnc_get_current_session ();
    request->generation = gnc_get_current_session_generation ();
    g_autofree char *directory = gnc_get_default_directory (GNC_PREFS_GROUP_OPEN_SAVE);
    native_open_dialog = create_file_chooser (parent, _("Open"),
        gnc_file_chooser_get_datafile_filters (), directory, GNC_FILE_DIALOG_OPEN, FALSE);
    GtkWidget *dialog = native_open_dialog;
    g_object_set_data_full (G_OBJECT (dialog), "native-open-request", request, native_open_request_free);
    request->parent_destroy_handler = g_signal_connect (parent, "destroy",
        G_CALLBACK (native_open_parent_destroyed), request);
    gtk_window_set_destroy_with_parent (GTK_WINDOW (dialog), TRUE);
    g_signal_connect (dialog, "destroy", G_CALLBACK (native_open_destroyed), NULL);
    g_signal_connect (dialog, "response", G_CALLBACK (native_open_response), request);
    gtk_widget_show (dialog);
}

/* Note: this dialog will only be used when dbi is not enabled
 *       paths used in it always refer to files and are
 *       never db uris
 */
void
gnc_file_export (GtkWindow *parent)
{
    const char *filename;
    char *default_dir = NULL;        /* Default to last open */
    char *last;

    ENTER(" ");

    last = gnc_history_get_last();
    if ( last && gnc_uri_targets_local_fs (last))
    {
        gchar *filepath = gnc_uri_get_path ( last );
        default_dir = g_path_get_dirname( filepath );
        g_free ( filepath );
    }
    else
        default_dir = gnc_get_default_directory(GNC_PREFS_GROUP_EXPORT);

    filename = gnc_file_dialog (parent, _("Save"),
                                gnc_file_chooser_get_datafile_filters(),
                                default_dir, GNC_FILE_DIALOG_SAVE);
    g_free ( last );
    g_free ( default_dir );
    if (!filename) return;

    gnc_file_do_export (parent, filename);

    LEAVE (" ");
}

/* Prevent the user from storing or exporting data files into the settings
 * directory.
 */
static gboolean
check_file_path (const char *path)
{
    /* Remember the directory as the default. */
     gchar *dir = g_path_get_dirname(path);
     const gchar *dotgnucash = gnc_userdata_dir();
     char *dirpath = dir;

     /* Prevent user from storing file in GnuCash' private configuration
      * directory (~/.gnucash by default in linux, but can be overridden)
      */
     while (strcmp(dir = g_path_get_dirname(dirpath), dirpath) != 0)
     {
         if (strcmp(dirpath, dotgnucash) == 0)
         {
             g_free (dir);
             g_free (dirpath);
             return TRUE;
         }
         g_free (dirpath);
         dirpath = dir;
     }
     g_free (dirpath);
     g_free(dir);
     return FALSE;
}


void
gnc_file_do_export(GtkWindow *parent, const char * filename)
{
    QofSession *current_session, *new_session;
    gboolean ok;
    QofBackendError io_err = ERR_BACKEND_NO_ERR;
    gchar *norm_file;
    gchar *newfile;
    const gchar *oldfile;

    gchar *scheme   = NULL;
    gchar *hostname = NULL;
    gchar *username = NULL;
    gchar *password = NULL;
    gchar *path = NULL;
    gint32 port = 0;

    ENTER(" ");

    /* Convert user input into a normalized uri
     * Note that the normalized uri for internal use can have a password */
    norm_file = gnc_uri_normalize_uri ( filename, TRUE );
    if (!norm_file)
    {
        show_session_error (parent, ERR_FILEIO_FILE_NOT_FOUND, filename,
                            GNC_FILE_DIALOG_EXPORT);
        return;
    }

    newfile = gnc_uri_add_extension (norm_file, GNC_DATAFILE_EXT);
    g_free (norm_file);
    gnc_uri_get_components (newfile, &scheme, &hostname,
                            &port, &username, &password, &path);

    /* Save As can't use the generic 'file' protocol. If the user didn't set
     * a specific protocol, assume the default 'xml'.
     */
    if (g_strcmp0 (scheme, "file") == 0)
    {
        g_free (scheme);
        scheme = g_strdup ("xml");
        norm_file = gnc_uri_create_uri (scheme, hostname, port,
                                        username, password, path);
        g_free (newfile);
        newfile = norm_file;
    }

    /* Some extra steps for file based uri's only
     * Note newfile is normalized uri so we can safely call
     * gnc_uri_is_file_scheme on it. */
    if (gnc_uri_is_file_scheme (scheme))
    {
        if (check_file_path (path))
        {
            show_session_error (parent, ERR_FILEIO_RESERVED_WRITE, newfile,
                    GNC_FILE_DIALOG_SAVE);
            return;
        }
        gnc_set_default_directory (GNC_PREFS_GROUP_OPEN_SAVE,
                       g_path_get_dirname(path));
    }
    /* Check to see if the user specified the same file as the current
     * file. If so, prevent the export from happening to avoid killing this file */
    current_session = gnc_get_current_session ();
    oldfile = qof_session_get_url(current_session);
    if (strlen (oldfile) && (strcmp(oldfile, newfile) == 0))
    {
        g_free (newfile);
        show_session_error (parent, ERR_FILEIO_WRITE_ERROR, filename,
                            GNC_FILE_DIALOG_EXPORT);
        return;
    }

    qof_event_suspend();

    /* -- this session code is NOT identical in FileOpen and FileSaveAs -- */

    new_session = qof_session_new (NULL);
    qof_session_begin (new_session, newfile, SESSION_NEW_STORE);

    io_err = qof_session_get_error (new_session);
    /* If the file exists and would be clobbered, ask the user */
    if (ERR_BACKEND_STORE_EXISTS == io_err)
    {
        const char *format = _("The file %s already exists. "
                               "Are you sure you want to overwrite it?");

        const char *name;
        if ( gnc_uri_is_file_uri ( newfile ) )
            name = gnc_uri_get_path ( newfile );
        else
            name = gnc_uri_normalize_uri ( newfile, FALSE );
        /* if user says cancel, we should break out */
        if (!gnc_verify_dialog (parent, FALSE, format, name))
        {
            return;
        }
        qof_session_begin (new_session, newfile, SESSION_NEW_OVERWRITE);
    }
    /* if file appears to be locked, ask the user ... */
    if (ERR_BACKEND_LOCKED == io_err || ERR_BACKEND_READONLY == io_err)
    {
        if (!show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_EXPORT))
        {
            /* user told us to ignore locks. So ignore them. */
            qof_session_begin (new_session, newfile, SESSION_BREAK_LOCK);
        }
    }

    /* --------------- END CORE SESSION CODE -------------- */

    /* use the current session to save to file */
    gnc_set_busy_cursor (NULL, TRUE);
    gnc_window_show_progress(_("Exporting file…"), 0.0);
    ok = qof_session_export (new_session, current_session,
                             gnc_window_show_progress);
    gnc_window_show_progress(NULL, -1.0);
    gnc_unset_busy_cursor (NULL);
    xaccLogDisable();
    qof_session_destroy (new_session);
    xaccLogEnable();
    qof_event_resume();

    if (!ok)
    {
        /* %s is the strerror(3) error string of the error that occurred. */
        const char *format = _("There was an error saving the file.\n\n%s");

        gnc_error_dialog (parent, format, strerror(errno));
        return;
    }
}

static gboolean been_here_before = FALSE;
static gboolean save_file_as (GtkWindow *parent, SaveQuery *query);
static gboolean do_save_file_as (GtkWindow *parent, const char *filename, SaveQuery *query);

static gboolean
save_file (GtkWindow *parent, SaveQuery *query)
{
    g_auto(SaveRequest) request = ++save_requests;
    if (native_open_responding && !gnc_file_save_query_active ())
        return FALSE;
    QofBackendError io_err;
    const char * newfile;
    QofSession *session;
    ENTER (" ");

    if (!gnc_current_session_exist ())
        return FALSE;

    /* hack alert -- Somehow make sure all in-progress edits get committed! */

    /* If we don't have a filename/path to save to get one. */
    session = gnc_get_current_session ();

    if (!strlen (qof_session_get_url (session)))
        return save_file_as (parent, query);

    if (qof_book_is_readonly(qof_session_get_book(session)))
    {
        const char *message = _("The database was opened read-only. "
                                "Do you want to save it to a different place?");
        gboolean accepted = query && query->native_session ?
            confirm_save_as (parent, GTK_BUTTONS_OK_CANCEL, GTK_RESPONSE_CANCEL, GTK_RESPONSE_OK, message) :
            gnc_ok_cancel_dialog (parent, GTK_RESPONSE_CANCEL, "%s", message) == GTK_RESPONSE_OK;
        return accepted && save_query_can_write (query, session) && save_file_as (parent, query);
    }

    /* use the current session to save to file */
    save_in_progress++;
    gnc_set_busy_cursor (NULL, !query);
    gnc_window_show_progress(_("Writing file…"), 0.0);
    gboolean current = save_query_can_write (query, session);
    gboolean native = query && query->native_session;
    if (current)
        qof_session_save (session, native ? NULL : gnc_window_show_progress);
    if (!native)
    {
        gnc_window_show_progress (NULL, -1.0);
        gnc_unset_busy_cursor (NULL);
    }
    save_in_progress--;
    if (!current || !save_query_session_is_current (query, session))
        return FALSE;

    /* Make sure everything's OK - disk could be full, file could have
       become read-only etc. */
    io_err = qof_session_get_error (session);
    /* The write may have completed before its owner was destroyed. Report
       that result without opening recovery UI or making the book dirty again. */
    if (!save_query_can_write (query, session))
        return io_err == ERR_BACKEND_NO_ERR;
    if (ERR_BACKEND_NO_ERR != io_err)
    {
        newfile = qof_session_get_url(session);
        show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_SAVE);

        if (been_here_before) return FALSE;
        been_here_before = TRUE;
        gboolean saved = save_file_as (parent, query);
        been_here_before = FALSE;
        return saved;
    }

    xaccReopenLog();
    gnc_add_history (session);
    gnc_hook_run(HOOK_BOOK_SAVED, session);
    LEAVE (" ");
    return TRUE;
}

typedef enum { SAVE_CURRENT, SAVE_AS, SAVE_TO_FILENAME } SaveAction;

static gboolean
run_save (GtkWindow *parent, SaveAction action, const char *filename)
{
    if (native_save_as_active || recent_credentials_active ||
        gnc_main_window_secondary_close_active () || gnc_file_save_in_progress () ||
        gnc_file_save_query_active () || !gnc_current_session_exist ())
        return FALSE;

    g_auto(SaveRequest) request = ++save_requests;
    QofBook *book = qof_session_get_book (gnc_get_current_session ());
    gboolean was_dirty = qof_book_session_not_saved (book);
    g_auto(SaveQuery) query = {0};
    init_save_query (&query, parent, book);
    gboolean saved = action == SAVE_CURRENT ? save_file (parent, &query)
        : action == SAVE_AS ? save_file_as (parent, &query) : do_save_file_as (parent, filename, &query);
    if (query_book_is_current (&query.book))
        gnc_main_window_save_completed (book, saved, was_dirty);
    return saved;
}

gboolean
gnc_file_save_with_result (GtkWindow *parent)
{
    return run_save (parent, SAVE_CURRENT, NULL);
}

void
gnc_file_save (GtkWindow *parent)
{
    gnc_file_save_with_result (parent);
}

static char *
save_as_directory (void)
{
    g_autofree char *last = gnc_history_get_last ();
    if (last && gnc_uri_targets_local_fs (last))
    {
        g_autofree char *path = gnc_uri_get_path (last);
        return g_path_get_dirname (path);
    }
    return gnc_get_default_directory (GNC_PREFS_GROUP_OPEN_SAVE);
}

/* Blocking fallback for callers that need the outcome before continuing. */
static gboolean
save_file_as (GtkWindow *parent, SaveQuery *query)
{
    g_auto(SaveRequest) request = ++save_requests;
    if (native_open_responding && !gnc_file_save_query_active ())
        return FALSE;
    /* Save As may move this book to another session. */
    if (native_open_dialog)
        gtk_widget_destroy (native_open_dialog);
    ENTER(" ");

    if (!gnc_current_session_exist () || !save_query_can_write (query, NULL))
    {
        LEAVE("No current save target.");
        return FALSE;
    }

    g_autofree char *directory = save_as_directory ();
    g_autofree char *filename = NULL;
    if (query && query->native_session)
    {
        /* Same-target save may need a synchronous recovery destination. */
        GtkWidget *dialog = create_file_chooser (parent, _("Save"),
            gnc_file_chooser_get_datafile_filters (), directory, GNC_FILE_DIALOG_SAVE, FALSE);
        g_autoptr(GtkWidget) hold = g_object_ref (dialog);
        gtk_window_set_destroy_with_parent (GTK_WINDOW (dialog), TRUE);
        if (run_first_dialog_response (dialog) == GTK_RESPONSE_ACCEPT)
            filename = get_file_chooser_selection (GTK_FILE_CHOOSER (dialog));
        gtk_widget_destroy (dialog);
    }
    else
        filename = run_file_dialog (parent, _("Save"), gnc_file_chooser_get_datafile_filters (),
                                    directory, GNC_FILE_DIALOG_SAVE,
                                    query && query->is_query &&
                                    (native_open_responding || query->open_generation));
    if (!filename || !save_query_can_write (query, NULL)) return FALSE;

    gboolean saved = do_save_file_as (parent, filename, query);
    LEAVE (" ");
    return saved;
}

void
gnc_file_save_as (GtkWindow *parent)
{
    run_save (parent, SAVE_AS, NULL);
}

gboolean
gnc_file_native_save_as_active (void)
{
    return native_save_as_active;
}

static void
native_save_as_end (gpointer data)
{
    SaveQuery *request = data;
    if (!request)
        return;
    clear_save_query (request);
    g_free (request);
    native_save_as_active = FALSE;
    gnc_file_save_request_leave ();
}

G_DEFINE_AUTOPTR_CLEANUP_FUNC (SaveQuery, native_save_as_end)

#define NATIVE_SAVE_AS_REQUEST "native-save-as-request"

static void
native_save_as_destroy (GtkWidget *dialog, gpointer unused G_GNUC_UNUSED)
{
    native_save_as_end (g_object_steal_data (G_OBJECT (dialog), NATIVE_SAVE_AS_REQUEST));
}

static void
native_save_as_response (GtkDialog *dialog, int response, gpointer unused G_GNUC_UNUSED)
{
    if (gtk_widget_in_destruction (GTK_WIDGET (dialog)))
        return;
    g_autoptr(GtkDialog) hold = g_object_ref (dialog);
    /* Take ownership before teardown. A second response or destroy signal
     * cannot complete or release the request while the first is in flight. */
    g_autoptr(SaveQuery) request = g_object_steal_data (G_OBJECT (dialog), NATIVE_SAVE_AS_REQUEST);
    if (!request)
        return;
    g_autofree char *filename = response == GTK_RESPONSE_ACCEPT ?
        gtk_file_chooser_get_filename (GTK_FILE_CHOOSER (dialog)) : NULL;
    gtk_widget_destroy (GTK_WIDGET (dialog));

    if (!filename || !save_query_can_write (request, NULL))
        return;
    g_autoptr(GtkWindow) owner = g_object_ref (request->owner);
    QofBook *book = qof_session_get_book (request->native_session);
    gboolean was_dirty = qof_book_session_not_saved (book);
    gnc_window_set_progressbar_window (GNC_WINDOW (owner));
    gboolean saved = do_save_file_as (owner, filename, request);
    if (save_query_can_write (request, NULL))
        gnc_main_window_save_completed (book, saved, was_dirty);
    gnc_window_show_progress (NULL, -1.0);
    gnc_unset_busy_cursor (NULL);
    if (gnc_window_get_progressbar_window () == GNC_WINDOW (owner))
        gnc_window_set_progressbar_window (NULL);
}

void
gnc_file_native_save_as_dialog (GtkWindow *parent)
{
    g_return_if_fail (GNC_IS_MAIN_WINDOW (parent));
    if (!gtk_widget_get_realized (GTK_WIDGET (parent)) ||
        gnc_main_window_is_quitting (GNC_MAIN_WINDOW (parent)) ||
        gnc_main_window_close_request_active () || gnc_file_open_request_active () ||
        gnc_file_save_request_active () || gnc_autosave_confirmation_active () ||
        !gnc_current_session_exist ())
        return;

    native_save_as_active = TRUE;
    gnc_file_save_request_enter ();
    g_autoptr(SaveQuery) request = g_new0 (SaveQuery, 1);
    request->native_session = gnc_get_current_session ();
    request->native_generation = gnc_get_current_session_generation ();
    init_save_query (request, parent, qof_session_get_book (request->native_session));
    if (!gnc_main_window_all_finish_pending () || !save_query_can_write (request, NULL))
        return;

    g_autofree char *directory = save_as_directory ();
    GtkWidget *dialog = create_file_chooser (parent, _("Save"),
        gnc_file_chooser_get_datafile_filters (), directory, GNC_FILE_DIALOG_SAVE, FALSE);
    if (!save_query_can_write (request, NULL))
    {
        gtk_widget_destroy (dialog);
        return;
    }
    g_object_set_data_full (G_OBJECT (dialog), NATIVE_SAVE_AS_REQUEST,
                            g_steal_pointer (&request), native_save_as_end);
    gtk_window_set_destroy_with_parent (GTK_WINDOW (dialog), TRUE);
    g_signal_connect_after (dialog, "destroy", G_CALLBACK (native_save_as_destroy), NULL);
    g_signal_connect (dialog, "response", G_CALLBACK (native_save_as_response), NULL);
    gtk_widget_show (dialog);
}

static gboolean
do_save_file_as (GtkWindow *parent, const char *filename, SaveQuery *query)
{
    gboolean native = query && query->native_session;
    g_auto(SaveRequest) request = ++save_requests;
    if (native_open_responding && !gnc_file_save_query_active ())
        return FALSE;
    /* Save As may move this book to another session. */
    if (native_open_dialog)
        gtk_widget_destroy (native_open_dialog);
    QofSession *new_session = NULL;
    QofSession *session;
    gchar *norm_file;
    gchar *newfile;
    const gchar *oldfile;

    gchar *scheme   = NULL;
    gchar *hostname = NULL;
    gchar *username = NULL;
    gchar *password = NULL;
    gchar *path = NULL;
    gint32 port = 0;


    QofBackendError io_err = ERR_BACKEND_NO_ERR;

    ENTER(" ");

    /* Convert user input into a normalized uri
     * Note that the normalized uri for internal use can have a password */
    norm_file = gnc_uri_normalize_uri ( filename, TRUE );
    if (!norm_file)
    {
        show_session_error (parent, ERR_FILEIO_FILE_NOT_FOUND, filename,
                            GNC_FILE_DIALOG_SAVE);
        return FALSE;
    }

    newfile = gnc_uri_add_extension (norm_file, GNC_DATAFILE_EXT);
    g_free (norm_file);
    gnc_uri_get_components (newfile, &scheme, &hostname,
                            &port, &username, &password, &path);

    /* Save As can't use the generic 'file' protocol. If the user didn't set
     * a specific protocol, assume the default 'xml'.
     */
    if (g_strcmp0 (scheme, "file") == 0)
    {
        g_free (scheme);
        scheme = g_strdup ("xml");
        norm_file = gnc_uri_create_uri (scheme, hostname, port,
                                        username, password, path);
        g_free (newfile);
        newfile = norm_file;
    }

    /* Some extra steps for file based uri's only
     * Note newfile is normalized uri so we can safely call
     * gnc_uri_is_file_scheme on it. */
    if (gnc_uri_is_file_scheme (scheme))
    {
        if (check_file_path (path))
        {
            show_session_error (parent, ERR_FILEIO_RESERVED_WRITE, newfile,
                    GNC_FILE_DIALOG_SAVE);
            return FALSE;
        }
        g_autofree char *directory = g_path_get_dirname (path);
        gnc_set_default_directory (GNC_PREFS_GROUP_OPEN_SAVE, directory);
    }

    /* Check to see if the user specified the same file as the current
     * file. If so, then just do a simple save, instead of a full save as */
    if (!save_query_can_write (query, NULL))
    {
        g_free (newfile);
        return FALSE;
    }
    session = gnc_get_current_session ();
    oldfile = qof_session_get_url(session);
    if (strlen (oldfile) && (strcmp(oldfile, newfile) == 0))
    {
        g_free (newfile);
        return save_file (parent, query);
    }

    /* Make sure all of the data from the old file is loaded */
    qof_event_suspend ();
    gnc_suspend_gui_refresh ();
    qof_session_ensure_all_data_loaded(session);
    gnc_resume_gui_refresh ();
    qof_event_resume ();
    
    if (!save_query_can_write (query, session))
    {
        g_free (newfile);
        return FALSE;
    }

    /* -- this session code is NOT identical in FileOpen and FileSaveAs -- */

    save_in_progress++;

    if (query)
    {
        /* Initial progress runs GTK callbacks. Validate before opening the
         * destination, which can take a lock and change the log basename. */
        gnc_set_busy_cursor (NULL, FALSE);
        gnc_window_show_progress (_("Writing file…"), 0.0);
        if (!save_query_can_write (query, session))
            goto abort_save_as;
    }

    new_session = qof_session_new (NULL);
    qof_session_begin (new_session, newfile, SESSION_NEW_STORE);

    io_err = qof_session_get_error (new_session);

    /* If the file exists and would be clobbered, ask the user */
    if (ERR_BACKEND_STORE_EXISTS == io_err)
    {
        const char *format = _("The file %s already exists. "
                               "Are you sure you want to overwrite it?");

        const char *name;
        if ( gnc_uri_is_file_uri ( newfile ) )
            name = gnc_uri_get_path ( newfile );
        else
            name = gnc_uri_normalize_uri ( newfile, FALSE );

        /* An accepted destination is not permission to overwrite it. */
        g_autofree char *message = native ? g_strdup_printf (format, name) : NULL;
        gboolean overwrite = native ? confirm_save_as (parent, GTK_BUTTONS_YES_NO,
            GTK_RESPONSE_NO, GTK_RESPONSE_YES, message) : gnc_verify_dialog (parent, FALSE, format, name);
        if (!overwrite || !save_query_can_write (query, session))
            goto abort_save_as;
        qof_session_begin (new_session, newfile, SESSION_NEW_OVERWRITE);
    }
    /* if file appears to be locked, ask the user ... */
    else if (ERR_BACKEND_LOCKED == io_err || ERR_BACKEND_READONLY == io_err)
    {
        if (!show_session_error_internal (parent, io_err, newfile, GNC_FILE_DIALOG_SAVE, native, NULL))
        {
            if (!save_query_can_write (query, session))
                goto abort_save_as;
            /* The original attempt did not see a destination file. If one
             * appeared while the user answered, get separate overwrite
             * consent before the legacy retry can take or override a lock. */
            if (native && g_file_test (path, G_FILE_TEST_EXISTS))
            {
                g_autofree char *message = g_strdup_printf (
                    _("The file %s already exists. Are you sure you want to overwrite it?"), path);
                if (!confirm_save_as (parent, GTK_BUTTONS_YES_NO, GTK_RESPONSE_NO,
                                     GTK_RESPONSE_YES, message) ||
                    !save_query_can_write (query, session))
                    goto abort_save_as;
            }
            qof_session_begin (new_session, newfile, SESSION_BREAK_LOCK);
        }
    }

    /* if the database doesn't exist, ask the user ... */
    else if ((ERR_FILEIO_FILE_NOT_FOUND == io_err) ||
             (ERR_BACKEND_NO_SUCH_DB == io_err) ||
             (ERR_SQL_DB_TOO_OLD == io_err))
    {
        if (!show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_SAVE))
        {
            if (!save_query_can_write (query, session))
                goto abort_save_as;
            /* user told us to create a new database. Do it. */
            qof_session_begin (new_session, newfile, SESSION_NEW_STORE);
        }
    }

    /* check again for session errors (since above dialog may have
     * cleared a file lock & moved things forward some more)
     * This time, errors will be fatal.
     */
    if (!save_query_can_write (query, session))
        goto abort_save_as;
    io_err = qof_session_get_error (new_session);
    if (ERR_BACKEND_NO_ERR != io_err)
    {
        show_session_error_internal (parent, io_err, newfile, GNC_FILE_DIALOG_SAVE, native, NULL);
        goto abort_save_as;
    }

    /* If the new "file" is a database, attempt to store the password
     * in a keyring. GnuCash itself will not save it.
     */
    if ( !gnc_uri_is_file_scheme (scheme))
        gnc_keyring_set_password ( scheme, hostname, port,
                                   path, username, password );

    if (query)
    {
        if (!save_query_can_write (query, session))
            goto abort_save_as;
        qof_book_mark_session_dirty (qof_session_get_book (session));
        if (!save_query_can_write (query, session))
            goto abort_save_as;
    }

    /* Prevent race condition between swapping the contents of the two
     * sessions, and actually installing the new session as the current
     * one. Any event callbacks that occur in this interval will have
     * problems if they check for the current book. */
    qof_event_suspend();

    /* if we got to here, then we've successfully gotten a new session */
    /* close up the old file session (if any) */
    qof_session_swap_data (session, new_session);
    if (!query)
        qof_book_mark_session_dirty (qof_session_get_book (new_session));

    qof_event_resume();


    if (!query)
    {
        gnc_set_busy_cursor (NULL, TRUE);
        gnc_window_show_progress (_("Writing file…"), 0.0);
    }
    /* The selected action owns its continuation, not just the chooser. Do
     * not reenter GTK while the backend writes with the book between sessions. */
    qof_session_save (new_session, native ? NULL : gnc_window_show_progress);
    if (!native)
    {
        gnc_window_show_progress (NULL, -1.0);
        gnc_unset_busy_cursor (NULL);
    }

    if (query && query->open_generation &&
        *query->open_generation != gnc_get_current_session_generation ())
    {
        qof_event_suspend ();
        if (gnc_current_session_exist () && gnc_get_current_session () == session)
            qof_session_swap_data (new_session, session);
        qof_event_resume ();
        goto abort_save_as;
    }

    io_err = qof_session_get_error( new_session );
    if ( ERR_BACKEND_NO_ERR != io_err )
    {
        /* Well, poop. The save failed, so the new session is invalid and we
         * need to restore the old one.
         */
        qof_event_suspend();
        qof_session_swap_data( new_session, session );
        qof_session_destroy( new_session );
        new_session = NULL;
        qof_event_resume();
        if (save_query_can_write (query, session))
            show_session_error (parent, io_err, newfile, GNC_FILE_DIALOG_SAVE);
    }
    else
    {
        /* Yay! Save was successful, we can dump the old session */
        qof_event_suspend();
        gnc_gui_component_reset_session (session, new_session);
        if (native)
        {
            /* Install the authorized successor before destroying the empty
             * exchange book: a destroy hook may replace the current slot. */
            gnc_set_current_session (NULL);
            gnc_set_current_session (new_session);
            query->native_session = new_session;
            query->native_generation += 2;
            xaccLogDisable ();
            qof_session_destroy (session);
            xaccLogEnable ();
        }
        else if (query && query->open_generation)
        {
            /* Adopt only this authorized same-book successor, before hooks
             * can replace the installed slot again. */
            QofSession *old = gnc_steal_current_session ();
            gnc_set_current_session (new_session);
            *query->open_generation += 2;
            xaccLogDisable ();
            qof_session_destroy (old);
            xaccLogEnable ();
        }
        else
        {
            gnc_clear_current_session ();
            gnc_set_current_session (new_session);
        }
        qof_event_resume ();
        if ((native || (query && query->open_generation)) &&
            !save_query_can_write (query, new_session))
        {
            g_free (newfile);
            save_in_progress--;
            return FALSE;
        }
        session = NULL;

        xaccReopenLog ();
        gnc_add_history (new_session);
        gnc_hook_run(HOOK_BOOK_SAVED, new_session);
    }
    /* --------------- END CORE SESSION CODE -------------- */

    save_in_progress--;

    g_free (newfile);
    LEAVE (" ");
    return io_err == ERR_BACKEND_NO_ERR;

abort_save_as:
    if (new_session)
    {
        xaccLogDisable ();
        qof_session_destroy (new_session);
        xaccLogEnable ();
    }
    if (query && !query->native_session)
    {
        gnc_window_show_progress (NULL, -1.0);
        gnc_unset_busy_cursor (NULL);
    }
    g_free (newfile);
    save_in_progress--;
    return FALSE;
}

void
gnc_file_do_save_as (GtkWindow *parent, const char *filename)
{
    run_save (parent, SAVE_TO_FILENAME, filename);
}

static void
revert_in_open_request (GtkWindow *parent)
{
    QofSession *session;
    const gchar *fileurl, *filename, *tmp;
    const gchar *title = _("Reverting will discard all unsaved changes to %s. Are you sure you want to proceed?");

    session = gnc_get_current_session ();
    g_auto(GWeakRef) book;
    g_weak_ref_init (&book, G_OBJECT (qof_session_get_book (session)));
    g_autoptr(GtkWindow) owner = parent ? g_object_ref (parent) : NULL;
    if (!gnc_main_window_all_finish_pending () || !query_book_is_current (&book) ||
        session != gnc_get_current_session () || (owner && !gtk_widget_get_realized (GTK_WIDGET (owner))))
        return;
    fileurl = qof_session_get_url (session);
    if (!strlen (fileurl))
        fileurl = _("<unknown>");
    if ((tmp = strrchr(fileurl, '/')) != NULL)
        filename = tmp + 1;
    else
        filename = fileurl;

    if (!gnc_verify_dialog (parent, FALSE, title, filename) || !query_book_is_current (&book) ||
        session != gnc_get_current_session () || (owner && !gtk_widget_get_realized (GTK_WIDGET (owner))))
        return;

    QofBook *current = qof_session_get_book (session);
    qof_book_mark_session_saved (current);
    gnc_file_open_file_in_request (parent, fileurl, qof_book_is_readonly (current));
}

void
gnc_file_revert (GtkWindow *parent)
{
    if (!gnc_file_open_request_begin ())
        return;
    revert_in_open_request (parent);
    gnc_file_open_request_end ();
}

void
gnc_file_quit (void)
{
    QofSession *session;

    if (!gnc_current_session_exist ())
        return;
    /* Do not dispatch pending edits after the final save or discard. */
    gnc_set_busy_cursor (NULL, FALSE);
    session = gnc_get_current_session ();

    /* disable events; otherwise the mass deletion of accounts and
     * transactions during shutdown would cause massive redraws */
    qof_event_suspend ();

    gnc_hook_run(HOOK_BOOK_CLOSED, session);
    gnc_close_gui_component_by_session (session);
    gnc_state_save (session);
    gnc_clear_current_session();

    qof_event_resume ();
    gnc_unset_busy_cursor (NULL);
}

void
gnc_file_set_shutdown_callback (GNCShutdownCB cb)
{
    shutdown_cb = cb;
}

gboolean
gnc_file_save_in_progress (void)
{
    if (gnc_current_session_exist())
    {
        QofSession *session = gnc_get_current_session();
        return (qof_session_save_in_progress(session) || save_in_progress > 0);
    }
    return FALSE;
}
