// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <gtk/gtk.h>
#include <glib/gi18n.h>
#include <gnc-option-impl.hpp>
#include "gnc-option-gtk-ui.hpp"

int main (int argc, char** argv)
{
    if (!gtk_init_check (&argc, &argv))
        return 77;

    auto window = gtk_window_new (GTK_WINDOW_TOPLEVEL);
    auto grid = gtk_grid_new ();
    gtk_container_add (GTK_CONTAINER (window), grid);
    GncOption flag {"General", "Flag", "a", "Flag", false, GncOptionUIType::BOOLEAN};
    using Key = GncOptionMultichoiceKeyType;
    GncOption choice {GncOptionMultichoiceValue {"General", "Choice", "b", "Choice", "one",
        {{"one", "First", Key::STRING}, {"two", "Second", Key::STRING}}}};
    std::vector<GncOption::WidgetValue> seen;
    auto record = [&](const auto& value) { seen.push_back (value); };
    flag.set_widget_changed (record);
    choice.set_widget_changed (record);
    create_option_widget<GncOptionUIType::BOOLEAN> (flag, GTK_GRID (grid), 0);
    create_option_widget<GncOptionUIType::MULTICHOICE> (choice, GTK_GRID (grid), 1);
    auto toggle = static_cast<GncOptionGtkUIItem*> (flag.get_ui_item ())->get_widget ();
    auto combo = static_cast<GncOptionGtkUIItem*> (choice.get_ui_item ())->get_widget ();
    gtk_toggle_button_set_active (GTK_TOGGLE_BUTTON (toggle), TRUE);
    gtk_combo_box_set_active (GTK_COMBO_BOX (combo), -1);
    gtk_combo_box_set_active (GTK_COMBO_BOX (combo), 1);
    g_assert_cmpuint (seen.size (), ==, 2);
    g_assert_true (std::get<bool> (seen[0]));
    g_assert_cmpstr (std::get<std::string> (seen[1]).c_str (), ==, "two");
    g_assert_true (flag.get_ui_item ()->get_dirty ());
    g_assert_false (flag.get_value<bool> ());
    g_assert_cmpuint (choice.get_value<uint16_t> (), ==, 0);
    choice.set_option_from_ui_item ();
    g_assert_cmpuint (choice.get_value<uint16_t> (), ==, 1);
    flag.set_widget_changed ({});
    gtk_toggle_button_set_active (GTK_TOGGLE_BUTTON (toggle), FALSE);
    g_assert_cmpuint (seen.size (), ==, 2);
    gtk_widget_destroy (window);
    return 0;
}
