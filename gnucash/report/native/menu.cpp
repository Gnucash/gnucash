// SPDX-License-Identifier: GPL-2.0-or-later
#include "menu.hpp"
#include "report.hpp"

namespace gnc::report
{
static constexpr auto marker = "gnc-native-reports";

void
remove_menu (GMenu* parent)
{
    auto model = G_MENU_MODEL (parent);
    for (int i = g_menu_model_get_n_items (model) - 1; i >= 0; --i)
    {
        gboolean native = FALSE;
        if (g_menu_model_get_item_attribute (model, i, marker, "b", &native) && native)
            g_menu_remove (parent, i);
    }
}

void
insert_menu (GMenu* parent, int position, const char* title, const char* open_label)
{
    g_autoptr(GMenu) reports = g_menu_new ();
    for (const auto& def : registry ())
    {
        g_autoptr(GMenuItem) item = g_menu_item_new (g_dgettext (nullptr, def.title), nullptr);
        g_menu_item_set_action_and_target (item, "gnc-native-reports.new", "s", def.guid);
        g_menu_append_item (reports, item);
    }
    g_autoptr(GMenu) submenu = g_menu_new ();
    g_menu_append_section (submenu, nullptr, G_MENU_MODEL (reports));
    g_menu_append (submenu, open_label, "gnc-native-reports.open");
    g_autoptr(GMenuItem) item = g_menu_item_new_submenu (title, G_MENU_MODEL (submenu));
    g_menu_item_set_attribute (item, marker, "b", TRUE);
    g_menu_insert_item (parent, position, item);
}
}
