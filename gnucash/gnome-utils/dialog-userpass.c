/********************************************************************\
 * dialog-userpass.c -- dialog for username/password entry          *
 * Copyright (C) 2001 Gnumatic, Inc.                                *
 * Author: Dave Peticolas <dave@krondo.com>                         *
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
#include <gtk/gtk.h>

#include "dialog-utils.h"
#include "dialog-userpass-private.h"
#include "gnc-ui.h"

typedef struct
{
    GtkWidget *dialog;
    GtkEntry *username;
    GtkEntry *password;
} UserpassDialog;

static gboolean
prepare_userpass_dialog (GtkBuilder *builder, UserpassDialog *prompt,
                         GtkWindow *parent, const char *heading,
                         const char *initial_username, const char *initial_password)
{
    if (parent && gtk_widget_in_destruction (GTK_WIDGET (parent)))
        return FALSE;

    gboolean loaded = gnc_builder_add_from_file (builder, "dialog-userpass.glade",
                                                 "username_password_dialog");
    GObject *dialog = gtk_builder_get_object (builder, "username_password_dialog");
    GObject *heading_label = gtk_builder_get_object (builder, "heading_label");
    GObject *username_entry = gtk_builder_get_object (builder, "username_entry");
    GObject *password_entry = gtk_builder_get_object (builder, "password_entry");
    if (!loaded || !GTK_IS_DIALOG (dialog) || !GTK_IS_LABEL (heading_label) ||
        !GTK_IS_ENTRY (username_entry) || !GTK_IS_ENTRY (password_entry))
    {
        if (loaded)
            g_warning ("Credential dialog layout is missing required widgets");
        if (GTK_IS_WIDGET (dialog))
            gtk_widget_destroy (GTK_WIDGET (dialog));
        return FALSE;
    }

    prompt->dialog = GTK_WIDGET (dialog);
    prompt->username = GTK_ENTRY (username_entry);
    prompt->password = GTK_ENTRY (password_entry);
    gtk_widget_set_name (prompt->dialog, "gnc-id-user-password");

    if (parent)
    {
        gtk_window_set_transient_for (GTK_WINDOW (dialog), parent);
        gtk_window_set_destroy_with_parent (GTK_WINDOW (dialog), TRUE);
    }

    if (heading)
        gtk_label_set_text (GTK_LABEL (heading_label), heading);

    if (initial_username)
        gtk_entry_set_text (prompt->username, initial_username);
    gtk_editable_select_region (GTK_EDITABLE (prompt->username), 0, -1);

    if (initial_password)
        gtk_entry_set_text (prompt->password, initial_password);
    return TRUE;
}

static void
read_userpass_entries (const UserpassDialog *prompt, char **username, char **password)
{
    *username = gtk_editable_get_chars (GTK_EDITABLE (prompt->username), 0, -1);
    *password = gtk_editable_get_chars (GTK_EDITABLE (prompt->password), 0, -1);
}

gboolean
gnc_get_username_password (GtkWidget *parent,
                           const char *heading,
                           const char *initial_username,
                           const char *initial_password,
                           char **username,
                           char **password)
{
    GtkWidget  *dialog;
    GtkWidget  *heading_label;
    GtkWidget  *username_entry;
    GtkWidget  *password_entry;
    GtkBuilder *builder;
    gint result;

    g_return_val_if_fail (username != NULL, FALSE);
    g_return_val_if_fail (password != NULL, FALSE);

    builder = gtk_builder_new();
    gnc_builder_add_from_file (builder, "dialog-userpass.glade", "username_password_dialog");

    dialog = GTK_WIDGET(gtk_builder_get_object (builder, "username_password_dialog"));

    // Set the name for this dialog so it can be easily manipulated with css
    gtk_widget_set_name (GTK_WIDGET(dialog), "gnc-id-user-password");

    if (parent)
        gtk_window_set_transient_for (GTK_WINDOW (dialog), GTK_WINDOW (parent));

    heading_label  = GTK_WIDGET(gtk_builder_get_object (builder, "heading_label"));
    username_entry = GTK_WIDGET(gtk_builder_get_object (builder, "username_entry"));
    password_entry = GTK_WIDGET(gtk_builder_get_object (builder, "password_entry"));

    if (heading)
        gtk_label_set_text (GTK_LABEL (heading_label), heading);

    if (initial_username)
        gtk_entry_set_text (GTK_ENTRY (username_entry), initial_username);
    gtk_editable_select_region (GTK_EDITABLE (username_entry), 0, -1);

    if (initial_password)
        gtk_entry_set_text (GTK_ENTRY (password_entry), initial_password);

    result = gtk_dialog_run(GTK_DIALOG (dialog));
    gtk_widget_hide(dialog);

    if (result == GTK_RESPONSE_OK)
    {
        *username = gtk_editable_get_chars (GTK_EDITABLE (username_entry), 0, -1);
        *password = gtk_editable_get_chars (GTK_EDITABLE (password_entry), 0, -1);

        gtk_widget_destroy(dialog);
        return TRUE;
    }

    *username = NULL;
    *password = NULL;

    g_object_unref(G_OBJECT(builder));

    gtk_widget_destroy(dialog);
    return FALSE;
}

typedef struct
{
    UserpassDialog prompt;
    GtkWidget *owner;
    gulong owner_destroy;
    GncUserpassValidate can_accept;
    GncUserpassCallback callback;
    gpointer user_data;
} UserpassRequest;

static gboolean
userpass_request_is_current (const UserpassRequest *request)
{
    return request->owner && !gtk_widget_in_destruction (request->owner) &&
           request->can_accept (request->user_data);
}

static void
finish_userpass_request (GtkDialog *prompt, gint response, UserpassRequest *request)
{
    g_autofree char *username = NULL;
    g_autofree char *password = NULL;
    GtkWidget *dialog = GTK_WIDGET (prompt);
    gboolean destroying = gtk_widget_in_destruction (dialog);

    g_signal_handlers_disconnect_by_data (dialog, request);
    if (!destroying && response == GTK_RESPONSE_OK && userpass_request_is_current (request))
        read_userpass_entries (&request->prompt, &username, &password);

    if (!destroying)
        gtk_widget_destroy (dialog);

    /* Destruction can notify other handlers which invalidate the request. */
    gboolean accepted = password && userpass_request_is_current (request);
    if (request->owner)
        g_signal_handler_disconnect (request->owner, request->owner_destroy);
    request->callback (accepted ? username : NULL, accepted ? password : NULL,
                       request->user_data);
    g_free (request);
}

static void
userpass_destroyed (GtkWidget *dialog, UserpassRequest *request)
{
    finish_userpass_request (GTK_DIALOG (dialog), GTK_RESPONSE_NONE, request);
}

gboolean
gnc_get_username_password_async (GtkWindow *owner, const char *heading,
                                 const char *initial_username,
                                 GncUserpassValidate can_accept,
                                 GncUserpassCallback callback, gpointer user_data)
{
    g_return_val_if_fail (GTK_IS_WINDOW (owner), FALSE);
    g_return_val_if_fail (can_accept && callback, FALSE);

    g_autoptr (GtkBuilder) builder = gtk_builder_new ();
    UserpassDialog prompt;
    if (!prepare_userpass_dialog (builder, &prompt, owner, heading, initial_username, NULL))
        return FALSE;

    UserpassRequest *request = g_new (UserpassRequest, 1);
    *request = (UserpassRequest) {prompt, GTK_WIDGET (owner), 0, can_accept, callback, user_data};
    request->owner_destroy = g_signal_connect (owner, "destroy", G_CALLBACK (gtk_widget_destroyed),
                                               &request->owner);
    gtk_window_set_modal (GTK_WINDOW (prompt.dialog), TRUE);
    g_signal_connect (prompt.dialog, "destroy", G_CALLBACK (userpass_destroyed), request);
    g_signal_connect (prompt.dialog, "response", G_CALLBACK (finish_userpass_request), request);
    gtk_window_present (GTK_WINDOW (prompt.dialog));
    return TRUE;
}
