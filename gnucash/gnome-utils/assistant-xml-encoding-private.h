/*
 * assistant-xml-encoding-private.h -- Internal XML encoding recovery entry point
 *
 * Copyright (C) 2026 GnuCash contributors
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>.
 */

#ifndef ASSISTANT_XML_ENCODING_PRIVATE_H
#define ASSISTANT_XML_ENCODING_PRIVATE_H

#include <gtk/gtk.h>

G_BEGIN_DECLS

/** Synchronous, owned conversion. can_write is rechecked after GTK progress
 * setup, immediately before saving; it must not dispatch events. user_data is
 * borrowed for this call. */
gboolean gnc_xml_convert_single_file_guarded (const gchar *filename, GtkWindow *owner,
                                              GSourceFunc can_write, gpointer user_data);

G_END_DECLS

#endif /* ASSISTANT_XML_ENCODING_PRIVATE_H */
