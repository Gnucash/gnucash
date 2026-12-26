// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <gtk/gtk.h>
#include <glib/gi18n.h>
#include "gnc-plugin-native-reports.h"
#include "gnc-plugin.h"
#include "gnc-plugin-manager.h"
#include "gnc-gtk-utils.h"
#include "gnc-plugin-page-native-report.h"
#include "dialog-native-report.h"
#include "gnc-gui-query.h"
#include "native/menu.hpp"

struct GncPluginNativeReports { GncPlugin parent; };
struct GncPluginNativeReportsClass { GncPluginClass parent; };
static GType gnc_plugin_native_reports_get_type ();
G_DEFINE_TYPE (GncPluginNativeReports, gnc_plugin_native_reports, GNC_TYPE_PLUGIN)

namespace
{
void
new_report (GSimpleAction*, GVariant* target, gpointer data)
{
    auto window = static_cast<GncMainWindowActionData*> (data)->window;
    gnc_native_report_dialog (GTK_WINDOW (window), g_variant_get_string (target, nullptr));
}

void
open_report (GSimpleAction*, GVariant*, gpointer data)
{
    auto window = static_cast<GncMainWindowActionData*> (data)->window;
    auto dialog = gtk_file_chooser_dialog_new (_("Open Report Configuration"), GTK_WINDOW (window),
        GTK_FILE_CHOOSER_ACTION_OPEN, _("_Cancel"), GTK_RESPONSE_CANCEL, _("_Open"), GTK_RESPONSE_ACCEPT, nullptr);
    auto filter = gtk_file_filter_new ();
    gtk_file_filter_set_name (filter, _("Native report configurations (*.json)"));
    gtk_file_filter_add_pattern (filter, "*.json");
    gtk_file_chooser_add_filter (GTK_FILE_CHOOSER (dialog), filter);
    g_autofree gchar* file = nullptr;
    if (gtk_dialog_run (GTK_DIALOG (dialog)) == GTK_RESPONSE_ACCEPT)
        file = gtk_file_chooser_get_filename (GTK_FILE_CHOOSER (dialog));
    gtk_widget_destroy (dialog);
    if (!file)
        return;
    try
    {
        auto options = gnc::report::load_config (file);
        gnc_main_window_open_page (window, gnc_plugin_page_native_report_new (std::move (options)));
    }
    catch (const std::exception& error)
    {
        gnc_error_dialog (GTK_WINDOW (window), "%s", error.what ());
    }
}

void
update_menu (GncMainWindow* window, bool add)
{
    GncMenuModelSearch search {};
    search.search_action_name = "ReportsPlaceholder0";
    if (!gnc_menubar_model_find_item (gnc_main_window_get_menu_model (window), &search))
        return;
    auto parent = G_MENU (search.model);
    if (add)
        gnc::report::insert_menu (parent, search.index, _("Native Reports"), _("Open Report Configuration…"));
    else
        gnc::report::remove_menu (parent);
}
}

static void
gnc_plugin_native_reports_class_init (GncPluginNativeReportsClass* klass)
{
    static GActionEntry actions[] {
        {"new", new_report, "s", nullptr, nullptr},
        {"open", open_report, nullptr, nullptr, nullptr}};
    auto plugin = GNC_PLUGIN_CLASS (klass);
    plugin->plugin_name = "gnc-plugin-native-reports";
    plugin->actions_name = "gnc-native-reports";
    plugin->actions = actions;
    plugin->n_actions = G_N_ELEMENTS (actions);
    plugin->add_to_window = [] (GncPlugin*, GncMainWindow* window, GQuark) { update_menu (window, true); };
    plugin->remove_from_window = [] (GncPlugin*, GncMainWindow* window, GQuark) { update_menu (window, false); };
}

static void
gnc_plugin_native_reports_init (GncPluginNativeReports*)
{
}

void
gnc_plugin_native_reports_new ()
{
    g_type_ensure (gnc_plugin_page_native_report_get_type ());
    auto plugin = GNC_PLUGIN (g_object_new (gnc_plugin_native_reports_get_type (), nullptr));
    gnc_plugin_manager_add_plugin (gnc_plugin_manager_get (), plugin);
}
