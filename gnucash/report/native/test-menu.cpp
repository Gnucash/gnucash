// SPDX-License-Identifier: GPL-2.0-or-later
#include "menu.hpp"
#include "report.hpp"
#include <set>

using namespace gnc::report;

int main ()
{
    g_autoptr(GMenu) parent = g_menu_new ();
    auto model = G_MENU_MODEL (parent);
    g_menu_append (parent, "Legacy", "other.reports");
    insert_menu (parent, 0, "Reports", "Open");
    g_assert_cmpint (g_menu_model_get_n_items (model), ==, 2);
    g_autoptr(GMenuModel) submenu = g_menu_model_get_item_link (model, 0, G_MENU_LINK_SUBMENU);
    g_autoptr(GMenuModel) reports = g_menu_model_get_item_link (submenu, 0, G_MENU_LINK_SECTION);
    g_autofree gchar* open = nullptr;
    g_menu_model_get_item_attribute (submenu, 1, G_MENU_ATTRIBUTE_ACTION, "s", &open);
    g_assert_cmpstr (open, ==, "gnc-native-reports.open");
    std::set<std::string> names, labels;
    for (int i = 0; i < g_menu_model_get_n_items (reports); ++i)
    {
        g_autofree gchar* guid = nullptr;
        g_autofree gchar* action = nullptr;
        g_autofree gchar* label = nullptr;
        g_menu_model_get_item_attribute (reports, i, G_MENU_ATTRIBUTE_ACTION, "s", &action);
        g_menu_model_get_item_attribute (reports, i, G_MENU_ATTRIBUTE_TARGET, "s", &guid);
        g_menu_model_get_item_attribute (reports, i, G_MENU_ATTRIBUTE_LABEL, "s", &label);
        g_assert_cmpstr (action, ==, "gnc-native-reports.new");
        g_assert_nonnull (guid);
        g_assert_cmpstr (lookup (guid).guid, ==, guid);
        g_assert_true (names.insert (lookup (guid).name).second);
        g_assert_true (labels.insert (label).second);
    }
    g_assert_cmpuint (names.size (), ==, registry ().size ());
    g_menu_prepend (parent, "Another plugin", "other.plugin");
    remove_menu (parent);
    remove_menu (parent);
    g_assert_cmpint (g_menu_model_get_n_items (model), ==, 2);
    g_assert_null (g_menu_model_get_item_link (model, 1, G_MENU_LINK_SUBMENU));
}
