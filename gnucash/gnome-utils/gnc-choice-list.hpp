// SPDX-License-Identifier: GPL-2.0-or-later

#ifndef GNC_CHOICE_LIST_HPP
#define GNC_CHOICE_LIST_HPP

#include <gtk/gtk.h>
#include <string>
#include <vector>

struct GncChoiceColumn
{
    std::string title;
    PangoEllipsizeMode ellipsize = PANGO_ELLIPSIZE_NONE;
    bool numeric = false;
};

/** Append a numbered list to a dialog. Activation emits GTK_RESPONSE_ACCEPT.
 *  The caller owns the response handler and any per-row application data. */
GtkListBox* gnc_choice_list_new (GtkDialog* dialog, GtkBox* content, int width,
                                 const std::vector<GncChoiceColumn>& columns);
GtkListBoxRow* gnc_choice_list_append (GtkListBox* list, const std::vector<std::string>& cells,
                                       GtkWidget* icon = nullptr);
void gnc_choice_list_clear (GtkListBox* list);
/** Select and focus a zero-based row, returning FALSE if it does not exist. */
gboolean gnc_choice_list_select (GtkListBox* list, int index);

#endif
