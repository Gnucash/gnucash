/********************************************************************\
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
/** @addtogroup Import_Export
    @{ */
/** @internal
@file import-match-picker.cpp
   @brief The transaction match picker dialog
   implementation
   @author Copyright (C) 2002 Benoit Grégoire
   @author Copyright (c) 2006 David Hampton <hampton@employees.org>
*/

#include <config.h>

#include <gtk/gtk.h>
#include <glib/gi18n.h>

#include "import-match-picker.h"
#include "qof.h"
#include "gnc-ui-util.h"
#include "dialog-utils.h"
#include "gnc-choice-list.hpp"
#include "gnc-prefs.h"

/********************************************************************\
 *   Constants   *
\********************************************************************/

#define GNC_PREFS_GROUP "dialogs.import.generic.match-picker"
#define GNC_PREF_DISPLAY_RECONCILED "display-reconciled"

enum downloaded_cols
{
    DOWNLOADED_COL_ACCOUNT = 0,
    DOWNLOADED_COL_DATE,
    DOWNLOADED_COL_AMOUNT,
    DOWNLOADED_COL_DESCRIPTION,
    DOWNLOADED_COL_MEMO,
    DOWNLOADED_COL_BALANCED,
    NUM_DOWNLOADED_COLS
};


struct MatchPicker
{
    GtkDialog* dialog;
    GtkListBox* list;
    GNCImportTransInfo* transaction;
    GNCImportPendingMatches* pending;
    GNCImportSettings* settings = gnc_import_Settings_new ();

    ~MatchPicker () { gnc_import_Settings_delete (settings); }
};

static void
add_column(GtkTreeView *view, const gchar *title, int col_num)
{
    GtkCellRenderer *renderer;
    GtkTreeViewColumn *column;

    renderer = gtk_cell_renderer_text_new();
    column = gtk_tree_view_column_new_with_attributes(title, renderer,
             "text", col_num,
             NULL);
    gtk_tree_view_append_column(view, column);
    g_object_set(G_OBJECT(column),
                 "reorderable", TRUE,
                 "resizable", TRUE,
                 NULL);
}

static void
show_downloaded_transaction (GtkTreeView* view, GNCImportTransInfo* transaction)
{
    auto store = gtk_list_store_new(NUM_DOWNLOADED_COLS,
                               G_TYPE_STRING, G_TYPE_STRING, G_TYPE_STRING,
                               G_TYPE_STRING, G_TYPE_STRING, G_TYPE_STRING);
    gtk_tree_view_set_model(view, GTK_TREE_MODEL(store));
    g_object_unref(store);

    add_column(view, _("Account"),     DOWNLOADED_COL_ACCOUNT);
    add_column(view, _("Date"),        DOWNLOADED_COL_DATE);
    add_column(view, _("Amount"),      DOWNLOADED_COL_AMOUNT);
    add_column(view, _("Description"), DOWNLOADED_COL_DESCRIPTION);
    add_column(view, _("Memo"),        DOWNLOADED_COL_MEMO);
    add_column(view, _("Balanced"),    DOWNLOADED_COL_BALANCED);

    auto split = gnc_import_TransInfo_get_fsplit (transaction);
    auto trans = gnc_import_TransInfo_get_trans (transaction);
    auto account = xaccAccountGetName(xaccSplitGetAccount(split));
    auto date = qof_print_date(xaccTransGetDate(trans));
    auto amount = g_strdup (xaccPrintAmount(xaccSplitGetAmount(split), gnc_split_amount_print_info(split, TRUE)));
    auto desc = xaccTransGetDescription(trans);
    auto memo = xaccSplitGetMemo(split);

    /*Imbalance*/
    /* Assume that the importer won't create a transaction that involves two or more
       currencies and no non-currency commodity.  In that case can use the simpler
       value imbalance check. */
    auto imbalance = g_strdup (xaccPrintAmount (xaccTransGetImbalanceValue(trans),
                                                gnc_commodity_print_info (xaccTransGetCurrency (trans), TRUE)));

    gtk_list_store_insert_with_values (store, nullptr, -1,
                        DOWNLOADED_COL_ACCOUNT, account,
                        DOWNLOADED_COL_DATE, date,
                        DOWNLOADED_COL_AMOUNT, amount,
                        DOWNLOADED_COL_DESCRIPTION, desc,
                        DOWNLOADED_COL_MEMO, memo,
                        DOWNLOADED_COL_BALANCED, imbalance,
                        -1);

    g_free (date);
    g_free (amount);
    g_free (imbalance);
}

static GNCImportMatchInfo*
selected_match (GtkListBox* list)
{
    auto row = gtk_list_box_get_selected_row (list);
    return row ? static_cast<GNCImportMatchInfo*> (
        g_object_get_data (G_OBJECT (row), "match-info")) : nullptr;
}

static void
populate_matches (GtkToggleButton* toggle, MatchPicker* picker)
{
    auto list = picker->list;
    auto show_reconciled = gtk_toggle_button_get_active (toggle);
    auto current = selected_match (list);
    if (!current)
        current = gnc_import_TransInfo_get_selected_match (picker->transaction);

    gnc_choice_list_clear (list);
    int selected = 0;
    int count = 0;
    for (auto node = gnc_import_TransInfo_get_match_list (picker->transaction);
         node; node = node->next)
    {
        auto match = static_cast<GNCImportMatchInfo*> (node->data);
        auto split = gnc_import_MatchInfo_get_split (match);
        auto reconciled = xaccSplitGetReconcile (split);
        if (!show_reconciled && reconciled != NREC)
            continue;

        auto trans = xaccSplitGetParent (split);
        auto score = gnc_import_MatchInfo_get_probability (match);
        auto type = gnc_import_PendingMatches_get_match_type (picker->pending, match);
        auto date = qof_print_date (xaccTransGetDate (trans));
        auto amount = xaccPrintAmount (xaccSplitGetAmount (split),
                                       gnc_split_amount_print_info (split, TRUE));
        auto description = xaccTransGetDescription (trans);
        auto memo = xaccSplitGetMemo (split);
        auto status = gnc_get_reconcile_str (reconciled);
        auto pending = type == GNCImportPending_MANUAL || type == GNCImportPending_AUTO
            ? g_strdup_printf ("%s (%s)", gnc_get_reconcile_str (CREC),
                               gnc_import_PendingMatches_get_type_str (type)) : nullptr;
        auto pixbuf = score ? gen_probability_pixbuf (score, picker->settings,
                                                       GTK_WIDGET (list)) : nullptr;
        auto icon = pixbuf ? gtk_image_new_from_pixbuf (pixbuf) : nullptr;
        g_clear_object (&pixbuf);

        auto row = gnc_choice_list_append (list, {std::to_string (score), date ? date : "", amount,
                                                description ? description : "",
                                                memo ? memo : "", status ? status : "",
                                                pending ? pending : ""}, icon);
        g_object_set_data (G_OBJECT (row), "match-info", match);
        g_free (date);
        g_free (pending);
        if (match == current)
            selected = count;
        ++count;
    }

    gtk_dialog_set_response_sensitive (picker->dialog, GTK_RESPONSE_ACCEPT, count > 0);
    if (count)
        gnc_choice_list_select (list, selected);
}

GtkWidget*
gnc_import_match_picker_new (GtkWindow* parent, GNCImportTransInfo* transaction,
                             GNCImportPendingMatches* pending_matches)
{
    auto builder = gtk_builder_new ();
    gnc_builder_add_from_file (builder, "dialog-import.glade", "match_picker_dialog");
    auto dialog = GTK_DIALOG (gtk_builder_get_object (builder, "match_picker_dialog"));
    auto window = GTK_WINDOW (dialog);
    gtk_window_set_transient_for (window, parent);
    gtk_window_set_modal (window, TRUE);
    gtk_window_set_destroy_with_parent (window, TRUE);
    gtk_widget_set_name (GTK_WIDGET (dialog), "gnc-id-import-matcher-picker");
    gnc_widget_style_context_add_class (GTK_WIDGET (dialog), "gnc-class-imports");

    auto view = GTK_TREE_VIEW (gtk_builder_get_object (builder, "download_view"));
    show_downloaded_transaction (view, transaction);
    auto box = GTK_BOX (gtk_builder_get_object (builder, "match_choices"));
    auto list = gnc_choice_list_new (dialog, box, 900,
        {{_("Confidence")}, {_("Date")}, {_("Amount"), PANGO_ELLIPSIZE_NONE, true},
         {_("Description"), PANGO_ELLIPSIZE_END}, {_("Memo"), PANGO_ELLIPSIZE_END},
         {_("Reconciled")}, {_("Pending Action")}});
    auto empty = gtk_label_new (_("No matching transactions to show."));
    gtk_widget_set_margin_top (empty, 12);
    gtk_widget_set_margin_bottom (empty, 12);
    gtk_list_box_set_placeholder (list, empty);

    auto picker = new MatchPicker {dialog, list, transaction, pending_matches};
    g_object_set_data_full (G_OBJECT (dialog), "match-picker", picker,
                            +[](gpointer p) { delete static_cast<MatchPicker*> (p); });
    auto toggle = GTK_TOGGLE_BUTTON (gtk_builder_get_object (builder, "hide_reconciled_check1"));
    gnc_prefs_bind (GNC_PREFS_GROUP, GNC_PREF_DISPLAY_RECONCILED, nullptr, toggle, "active");
    g_signal_connect (toggle, "toggled", G_CALLBACK (populate_matches), picker);
    populate_matches (toggle, picker);
    gnc_restore_window_size (GNC_PREFS_GROUP, window, parent);
    g_object_unref (builder);
    return GTK_WIDGET (dialog);
}

GNCImportTransInfo*
gnc_import_match_picker_finish (GtkDialog* dialog, int response)
{
    gnc_save_window_size (GNC_PREFS_GROUP, GTK_WINDOW (dialog));
    if (response != GTK_RESPONSE_ACCEPT)
        return nullptr;

    auto picker = static_cast<MatchPicker*> (g_object_get_data (G_OBJECT (dialog), "match-picker"));
    auto transaction = picker->transaction;
    auto match = selected_match (picker->list);
    auto old = gnc_import_TransInfo_get_selected_match (transaction);
    if (!match || match == old || !g_list_find (gnc_import_TransInfo_get_match_list (transaction), match))
        return nullptr;

    auto manual = gnc_import_TransInfo_get_match_selected_manually (transaction);
    if (old)
        gnc_import_PendingMatches_remove_match (picker->pending, old, manual);
    gnc_import_TransInfo_set_selected_match_info (transaction, match, TRUE);
    gnc_import_PendingMatches_add_match (picker->pending, match, TRUE);
    return transaction;
}

/** @} */
