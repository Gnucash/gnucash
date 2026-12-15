// SPDX-License-Identifier: GPL-2.0-or-later

#include <config.h>

#include "gnc-choice-list.hpp"
#include <glib/gi18n.h>

struct ChoiceLayout
{
    std::vector<GncChoiceColumn> columns;
    std::vector<GtkSizeGroup*> groups;
    int count = 0;

    ~ChoiceLayout ()
    {
        for (auto group : groups)
            g_object_unref (group);
    }
};

static GtkGrid*
make_grid ()
{
    auto grid = GTK_GRID (gtk_grid_new ());
    gtk_grid_set_column_spacing (grid, 10);
    gtk_widget_set_margin_start (GTK_WIDGET (grid), 4);
    gtk_widget_set_margin_end (GTK_WIDGET (grid), 8);
    return grid;
}

static void
add_cell (const ChoiceLayout& layout, GtkGrid* grid, int column, GtkWidget* widget)
{
    gtk_size_group_add_widget (layout.groups[column], widget);
    gtk_grid_attach (grid, widget, column, 0, 1, 1);
}

static void
add_text (const ChoiceLayout& layout, GtkGrid* grid, size_t index, const char* text,
          GtkWidget* icon = nullptr)
{
    auto label = GTK_LABEL (gtk_label_new (text));
    const auto& column = layout.columns[index];
    gtk_label_set_xalign (label, column.numeric ? 1.0f : 0.0f);
    if (column.ellipsize != PANGO_ELLIPSIZE_NONE)
    {
        gtk_label_set_ellipsize (label, column.ellipsize);
        gtk_widget_set_hexpand (GTK_WIDGET (label), TRUE);
        gtk_widget_set_tooltip_text (GTK_WIDGET (label), text);
    }
    auto cell = GTK_WIDGET (label);
    if (icon)
    {
        auto pair = GTK_GRID (gtk_grid_new ());
        gtk_grid_set_column_spacing (pair, 5);
        gtk_grid_attach (pair, icon, 0, 0, 1, 1);
        gtk_grid_attach (pair, cell, 1, 0, 1, 1);
        cell = GTK_WIDGET (pair);
    }
    add_cell (layout, grid, index + 1, cell);
}

gboolean
gnc_choice_list_select (GtkListBox* list, int index)
{
    auto row = gtk_list_box_get_row_at_index (list, index);
    if (!row)
        return FALSE;

    gtk_list_box_select_row (list, row);
    gtk_widget_grab_focus (GTK_WIDGET (row));
    return TRUE;
}

static gboolean
handle_number (GtkListBox* list, guint keyval, guint state)
{
    if (state & gtk_accelerator_get_default_mod_mask ())
        return FALSE;

    if (keyval >= GDK_KEY_1 && keyval <= GDK_KEY_9)
        return gnc_choice_list_select (list, keyval - GDK_KEY_1);

    if (keyval >= GDK_KEY_KP_1 && keyval <= GDK_KEY_KP_9)
        return gnc_choice_list_select (list, keyval - GDK_KEY_KP_1);

    return FALSE;
}

static GtkWidget*
shortcut_button (GtkListBoxRow* row, int number)
{
    auto key = "_" + std::to_string (number);
    auto button = gtk_button_new_with_mnemonic (key.c_str ());
    auto hint = g_strdup_printf (_("Activate this item (Alt+%d)"), number);
    gtk_widget_set_tooltip_text (button, hint);
    g_free (hint);
#if GTK_CHECK_VERSION(4, 0, 0)
    gtk_button_set_has_frame (GTK_BUTTON (button), FALSE);
    gtk_widget_set_focusable (button, FALSE);
#else
    gtk_button_set_relief (GTK_BUTTON (button), GTK_RELIEF_NONE);
    gtk_widget_set_can_focus (button, FALSE);
#endif
    auto clicked = +[](GtkButton*, GtkListBoxRow* target)
    {
        gtk_widget_activate (GTK_WIDGET (target));
    };

    g_signal_connect (button, "clicked", G_CALLBACK (clicked), row);
    return button;
}

GtkListBox*
gnc_choice_list_new (GtkDialog* dialog, GtkBox* content, int width,
                     const std::vector<GncChoiceColumn>& columns)
{
    auto list = GTK_LIST_BOX (gtk_list_box_new ());
    gtk_widget_set_name (GTK_WIDGET (list), "gnc-id-choice-list");
    gtk_list_box_set_selection_mode (list, GTK_SELECTION_BROWSE);
    gtk_list_box_set_activate_on_single_click (list, FALSE);

    auto layout = new ChoiceLayout {columns, std::vector<GtkSizeGroup*> (columns.size () + 1)};
    for (auto& group : layout->groups)
        group = gtk_size_group_new (GTK_SIZE_GROUP_HORIZONTAL);
    g_object_set_data_full (G_OBJECT (list), "choice-layout", layout,
                            +[](gpointer data) { delete static_cast<ChoiceLayout*> (data); });

    auto header = make_grid ();
    gtk_widget_set_name (GTK_WIDGET (header), "gnc-id-choice-header");
    gtk_widget_set_margin_top (GTK_WIDGET (header), 6);
    gtk_widget_set_margin_bottom (GTK_WIDGET (header), 6);
    add_cell (*layout, header, 0, gtk_label_new (""));
    for (size_t i = 0; i < columns.size (); ++i)
        add_text (*layout, header, i, columns[i].title.c_str ());

    auto activate = +[](GtkListBox* box, GtkListBoxRow* row, GtkDialog* dialog)
    {
        gtk_list_box_select_row (box, row);
        gtk_dialog_response (dialog, GTK_RESPONSE_ACCEPT);
    };

    g_signal_connect (list, "row-activated", G_CALLBACK (activate), dialog);

#if GTK_CHECK_VERSION(4, 0, 0)
    auto key_pressed = +[](GtkEventControllerKey*, guint keyval, guint,
                           GdkModifierType state, GtkListBox* list)
    {
        return handle_number (list, keyval, state);
    };

    auto controller = gtk_event_controller_key_new ();
    g_signal_connect (controller, "key-pressed", G_CALLBACK (key_pressed), list);
    gtk_widget_add_controller (GTK_WIDGET (list), controller);
#else
    auto key_pressed = +[](GtkListBox* list, GdkEventKey* event, gpointer)
    {
        return handle_number (list, event->keyval, event->state);
    };

    g_signal_connect (list, "key-press-event", G_CALLBACK (key_pressed), nullptr);
#endif

    auto window = GTK_WIDGET (gtk_window_get_transient_for (GTK_WINDOW (dialog)));
    auto display = gtk_widget_get_display (window);
    GdkRectangle workarea;
#if GTK_CHECK_VERSION(4, 0, 0)
    auto surface = gtk_native_get_surface (GTK_NATIVE (window));
    gdk_monitor_get_geometry (gdk_display_get_monitor_at_surface (display, surface), &workarea);
    auto scroll = GTK_SCROLLED_WINDOW (gtk_scrolled_window_new ());
    gtk_scrolled_window_set_child (scroll, GTK_WIDGET (list));
    gtk_box_append (content, GTK_WIDGET (header));
    gtk_box_append (content, GTK_WIDGET (scroll));
#else
    auto monitor = gdk_display_get_monitor_at_window (display, gtk_widget_get_window (window));
    gdk_monitor_get_workarea (monitor, &workarea);
    auto scroll = GTK_SCROLLED_WINDOW (gtk_scrolled_window_new (nullptr, nullptr));
    gtk_container_add (GTK_CONTAINER (scroll), GTK_WIDGET (list));
    gtk_box_pack_start (content, GTK_WIDGET (header), FALSE, FALSE, 0);
    gtk_box_pack_start (content, GTK_WIDGET (scroll), TRUE, TRUE, 0);
#endif
    gtk_scrolled_window_set_max_content_height (scroll, workarea.height * 3 / 4);
    gtk_scrolled_window_set_propagate_natural_height (scroll, TRUE);
    gtk_widget_set_size_request (GTK_WIDGET (scroll), MIN (width, workarea.width * 9 / 10), -1);
    gtk_widget_set_vexpand (GTK_WIDGET (scroll), TRUE);
    return list;
}

GtkListBoxRow*
gnc_choice_list_append (GtkListBox* list, const std::vector<std::string>& cells, GtkWidget* icon)
{
    auto layout = static_cast<ChoiceLayout*> (g_object_get_data (G_OBJECT (list), "choice-layout"));
    g_return_val_if_fail (layout && cells.size () == layout->columns.size (), nullptr);

    auto row = GTK_LIST_BOX_ROW (gtk_list_box_row_new ());
    auto grid = make_grid ();
    auto number = ++layout->count;
    auto key = number <= 9 ? shortcut_button (row, number) : gtk_label_new ("");
    add_cell (*layout, grid, 0, key);
    for (size_t i = 0; i < cells.size (); ++i)
        add_text (*layout, grid, i, cells[i].c_str (), i == 0 ? icon : nullptr);

#if GTK_CHECK_VERSION(4, 0, 0)
    gtk_list_box_row_set_child (row, GTK_WIDGET (grid));
#else
    gtk_container_add (GTK_CONTAINER (row), GTK_WIDGET (grid));
    gtk_widget_show_all (GTK_WIDGET (row));
#endif
    gtk_list_box_insert (list, GTK_WIDGET (row), -1);
    return row;
}

void
gnc_choice_list_clear (GtkListBox* list)
{
    auto layout = static_cast<ChoiceLayout*> (g_object_get_data (G_OBJECT (list), "choice-layout"));
    while (auto row = gtk_list_box_get_row_at_index (list, 0))
    {
#if GTK_CHECK_VERSION(4, 0, 0)
        gtk_list_box_remove (list, GTK_WIDGET (row));
#else
        gtk_widget_destroy (GTK_WIDGET (row));
#endif
    }
    layout->count = 0;
}
