// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <glib/gi18n.h>
#include <gnc-ui-util.h>
#include "gnc-plugin-page-native-report.h"
#include "gnc-main-window.h"
#include "gnc-gui-query.h"
#include "gnc-html.h"
#include "gnc-html-factory.hpp"
#include <memory>
#include <sstream>
#include <stdexcept>
#include <utility>

struct GncPluginPageNativeReport
{
    GncPluginPage parent;
    gnc::report::Report* report;
    GncHtml* html;
};

struct GncPluginPageNativeReportClass
{
    GncPluginPageClass parent;
};

G_DEFINE_TYPE (GncPluginPageNativeReport, gnc_plugin_page_native_report, GNC_TYPE_PLUGIN_PAGE)

GncPluginPage*
gnc_plugin_page_native_report_new (gnc::report::Options options)
{
    auto report = std::make_unique<gnc::report::Report> (std::move (options));
    auto page = static_cast<GncPluginPageNativeReport*> (g_object_new (gnc_plugin_page_native_report_get_type (),
                                                 "page-name", report->title (),
                                                 "ui-description", "gnc-plugin-page-native-report.ui", nullptr));
    page->report = report.release ();
    gnc_plugin_page_add_book (&page->parent, gnc_get_current_book ());
    return &page->parent;
}

namespace
{
using Page = GncPluginPageNativeReport;

void
reload (GSimpleAction*, GVariant*, gpointer data)
{
    auto page = static_cast<Page*> (data);
    if (!page->html)
        return;
    try
    {
        auto book = gnc_get_current_book ();
        if (!book || !gnc_plugin_page_has_book (&page->parent, book))
            throw std::runtime_error (_("The report book is no longer open."));
        std::ostringstream output;
        page->report->render (book, "html", output);
        gnc_html_load_html_string (page->html, output.str ().c_str ());
    }
    catch (const std::exception& error)
    {
        auto message = g_markup_printf_escaped ("<p>%s</p>", error.what ());
        gnc_html_load_html_string (page->html, message);
        g_free (message);
    }
}

void
save_config (GSimpleAction*, GVariant*, gpointer data)
{
    auto page = static_cast<Page*> (data);
    auto parent = GTK_WINDOW (page->parent.window);
    auto dialog = gtk_file_chooser_dialog_new (_("Save Report Configuration As"), parent,
        GTK_FILE_CHOOSER_ACTION_SAVE, _("_Cancel"), GTK_RESPONSE_CANCEL, _("_Save"), GTK_RESPONSE_ACCEPT, nullptr);
    auto& options = page->report->options ();
    auto name = std::string {gnc::report::lookup (options.report).name} + ".json";
    gtk_file_chooser_set_current_name (GTK_FILE_CHOOSER (dialog), name.c_str ());
    while (gtk_dialog_run (GTK_DIALOG (dialog)) == GTK_RESPONSE_ACCEPT)
    {
        g_autofree gchar* file = gtk_file_chooser_get_filename (GTK_FILE_CHOOSER (dialog));
        if (!file)
            break;
        try
        {
            std::string path {file};
            if (!g_str_has_suffix (file, ".json"))
                path += ".json";
            gnc::report::save_config (path, options);
            break;
        }
        catch (const std::exception& error)
        {
            gnc_error_dialog (GTK_WINDOW (dialog), "%s", error.what ());
        }
    }
    gtk_widget_destroy (dialog);
}

void
print_report (GSimpleAction*, GVariant*, gpointer data)
{
    auto page = static_cast<Page*> (data);
    if (page->html)
        gnc_html_print (page->html, gnc_plugin_page_get_page_name (&page->parent));
}

GtkWidget*
create_widget (GncPluginPage* parent)
{
    auto page = reinterpret_cast<Page*> (parent);
    page->html = gnc_html_factory_create_html ();
    gnc_html_set_parent (page->html, GTK_WINDOW (parent->window));
    auto frame = gtk_frame_new (nullptr);
    gtk_frame_set_shadow_type (GTK_FRAME (frame), GTK_SHADOW_NONE);
    gtk_container_add (GTK_CONTAINER (frame), gnc_html_get_widget (page->html));
    reload (nullptr, nullptr, page);
    gtk_widget_show_all (frame);
    return frame;
}

void
destroy_widget (GncPluginPage* parent)
{
    auto page = reinterpret_cast<Page*> (parent);
    if (page->html)
        gnc_html_destroy (std::exchange (page->html, nullptr));
}

gboolean
focus_page (GncPluginPage* parent)
{
    static const gchar* items[] {"FilePlaceholder3", "ViewPlaceholder4", nullptr};
    gnc_main_window_update_menu_and_toolbar (GNC_MAIN_WINDOW (parent->window), parent, items);
    auto page = reinterpret_cast<Page*> (parent);
    if (page->html)
    {
        gnc_html_set_parent (page->html, GTK_WINDOW (parent->window));
        gtk_widget_grab_focus (gnc_html_get_widget (page->html));
    }
    return FALSE;
}

void
save_page (GncPluginPage* parent, GKeyFile* file, const char* group)
{
    auto page = reinterpret_cast<Page*> (parent);
    try
    {
        auto json = gnc::report::serialize (page->report->options ());
        g_key_file_set_string (file, group, "NativeReport", json.c_str ());
    }
    catch (const std::exception& error)
    {
        g_warning ("Cannot save native report: %s", error.what ());
    }
}

GncPluginPage*
restore_page (GtkWidget*, GKeyFile* file, const char* group)
{
    g_autofree auto json = g_key_file_get_string (file, group, "NativeReport", nullptr);
    if (!json)
        return nullptr;
    try
    {
        return gnc_plugin_page_native_report_new (gnc::report::deserialize (json));
    }
    catch (const std::exception& error)
    {
        g_warning ("Cannot restore native report: %s", error.what ());
        return nullptr;
    }
}
}

static void
gnc_plugin_page_native_report_class_init (GncPluginPageNativeReportClass* klass)
{
    auto base = GNC_PLUGIN_PAGE_CLASS (klass);
    base->plugin_name = "GncPluginPageNativeReport";
    base->create_widget = create_widget;
    base->destroy_widget = destroy_widget;
    base->focus_page_function = focus_page;
    base->save_page = save_page;
    base->recreate_page = restore_page;
    G_OBJECT_CLASS (klass)->finalize = [] (GObject* object)
    {
        delete reinterpret_cast<Page*> (object)->report;
        G_OBJECT_CLASS (gnc_plugin_page_native_report_parent_class)->finalize (object);
    };
}

static void
gnc_plugin_page_native_report_init (GncPluginPageNativeReport* page)
{
    static const GActionEntry actions[] {
        {"NativeReportReloadAction", reload, nullptr, nullptr, nullptr},
        {"NativeReportSaveAction", save_config, nullptr, nullptr, nullptr},
        {"NativeReportPrintAction", print_report, nullptr, nullptr, nullptr}};
    auto group = gnc_plugin_page_create_action_group (&page->parent, "GncPluginPageNativeReportActions");
    g_action_map_add_action_entries (G_ACTION_MAP (group), actions, G_N_ELEMENTS (actions), page);
    g_signal_connect (page, "inserted", G_CALLBACK (gnc_plugin_page_inserted_cb), nullptr);
}
