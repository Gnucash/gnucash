/*
 * dialog-userpass-private.h -- Internal credential prompt interface.
 *
 * Copyright (C) 2026 GnuCash contributors
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License as
 * published by the Free Software Foundation; either version 2 of
 * the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>.
 */

#ifndef GNC_DIALOG_USERPASS_PRIVATE_H
#define GNC_DIALOG_USERPASS_PRIVATE_H

#include <gtk/gtk.h>

G_BEGIN_DECLS

/** Check that the caller's request is still current. May be called more than
 * once; must not mutate the request or dispatch events. */
typedef gboolean (*GncUserpassValidate) (gpointer user_data);

/** Receive borrowed strings on explicit, current OK, otherwise two NULLs.
 * Rejection is for cleanup only; it must not continue the operation. */
typedef void (*GncUserpassCallback) (const char *username, const char *password,
                                     gpointer user_data);

/** Present a modal prompt without a nested event loop. Pass a live owner.
 * FALSE means the prompt could not be presented and no callback will run.
 * On TRUE the callback runs once on response or destruction. Keep user_data
 * alive until the callback, which may run during presentation on teardown. */
gboolean gnc_get_username_password_async (GtkWindow *owner, const char *heading,
                                          const char *initial_username,
                                          GncUserpassValidate can_accept,
                                          GncUserpassCallback callback, gpointer user_data);

G_END_DECLS

#endif /* GNC_DIALOG_USERPASS_PRIVATE_H */
