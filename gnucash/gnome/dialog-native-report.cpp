// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <glib/gi18n.h>
#include <gtk/gtk.h>
#include <gnc-optiondb-impl.hpp>
#include <gnc-optiondb.h>
#include <gnc-ui-util.h>
#include "dialog-options.hpp"
#include "gnc-html.h"
#include "gnc-html-factory.hpp"
#include "native/report.hpp"
#include <sstream>
#include <stdexcept>

namespace
{
constexpr auto general = N_("General");
constexpr auto report_name = N_("Report");
constexpr auto start_date = N_("Start Date");
constexpr auto end_date = N_("End Date");
constexpr auto omit_zero = N_("Omit zero balances");
constexpr auto currency = N_("Report currency code");
constexpr auto price_source = N_("Price Source");
constexpr auto monthly = N_("Show monthly columns");

std::string
date_string (GDate date)
{
    char buf[11];
    if (!g_date_strftime (buf, sizeof buf, "%Y-%m-%d", &date))
        throw std::invalid_argument (_("Invalid report date"));
    return buf;
}

gnc::report::Options
read_options (GncOptionDB* db)
{
    gnc::report::Options options;
    options.report = db->lookup_string_option (general, report_name);
    options.currency = db->lookup_string_option (general, currency);
    options.price_source = db->lookup_string_option (general, price_source);
    options.omit_zero = db->find_option (general, omit_zero)->get_value<bool> ();
    auto start = time64_to_gdate (db->find_option (general, start_date)->get_value<time64> ());
    auto end = time64_to_gdate (db->find_option (general, end_date)->get_value<time64> ());
    options.start = date_string (start);
    if (db->find_option (general, monthly)->get_value<bool> ())
    {
        auto current = start;
        while (g_date_compare (&current, &end) < 0)
        {
            g_date_set_day (&current, g_date_get_days_in_month (g_date_get_month (&current), g_date_get_year (&current)));
            if (g_date_compare (&current, &end) >= 0)
                break;
            options.ends.push_back (date_string (current));
            g_date_add_days (&current, 1);
        }
    }
    options.ends.push_back (date_string (end));
    return options;
}

void
show_error (GtkWindow* parent, const char* error)
{
    auto dialog = gtk_message_dialog_new (parent, GTK_DIALOG_MODAL, GTK_MESSAGE_ERROR, GTK_BUTTONS_CLOSE, "%s", error);
    gtk_dialog_run (GTK_DIALOG (dialog));
    gtk_widget_destroy (dialog);
}

void
apply (GncOptionsDialog* editor, gpointer)
{
    auto parent = GTK_WINDOW (editor->get_widget ());
    try
    {
        auto db = editor->get_option_db ();
        if (auto errors = gnc_option_db_commit (db))
        {
            g_list_free (errors);
            throw std::invalid_argument (_("Check the report options."));
        }
        auto options = read_options (db);
        std::ostringstream output;
        gnc::report::render (gnc_get_current_book (), options, "html", output);
        auto title = gnc::report::lookup (options.report).title;
        auto preview = gtk_dialog_new_with_buttons (title, parent, GTK_DIALOG_MODAL, _("_Print"), GTK_RESPONSE_APPLY,
                                                    _("_Close"), GTK_RESPONSE_CLOSE, nullptr);
        auto html = gnc_html_factory_create_html ();
        gnc_html_set_parent (html, GTK_WINDOW (preview));
        gtk_window_set_default_size (GTK_WINDOW (preview), 960, 640);
        gtk_box_pack_start (GTK_BOX (gtk_dialog_get_content_area (GTK_DIALOG (preview))),
                            gnc_html_get_widget (html), TRUE, TRUE, 0);
        gtk_widget_show_all (preview);
        gnc_html_load_html_string (html, output.str ().c_str ());
        while (gtk_dialog_run (GTK_DIALOG (preview)) == GTK_RESPONSE_APPLY)
            gnc_html_print (html, title);
        gnc_html_destroy (html);
        gtk_widget_destroy (preview);
    }
    catch (const std::exception& error)
    {
        show_error (parent, error.what ());
    }
}

void
close_editor (GncOptionsDialog* editor, gpointer)
{
    auto db = editor->get_option_db ();
    delete editor;
    delete db;
}
}

extern "C" void
gnc_native_report_dialog (GtkWindow* parent)
{
    try
    {
        GncOptionDBPtr db {gnc_option_db_new ()};
        GncMultichoiceOptionChoices choices;
        for (const auto& def : gnc::report::registry ())
            choices.emplace_back (def.name, def.title, GncOptionMultichoiceKeyType::STRING);
        gnc_register_multichoice_option (db.get (), general, report_name, "a", N_("Choose a native report."),
                                         "summary", std::move (choices));
        gnc_register_start_date_option (db.get (), general, start_date, "b", N_("First day of the reporting period."));
        gnc_register_end_date_option (db.get (), general, end_date, "c", N_("Last day of the reporting period."));
        gnc_register_simple_boolean_option (db.get (), general, monthly, "d", N_("Show month ends in statements and charts."), false);
        gnc_register_simple_boolean_option (db.get (), general, omit_zero, "e", N_("Hide accounts with zero balances."), true);
        gnc_register_string_option (db.get (), general, currency, "f",
                                    N_("Enter a currency such as AUD for statements and charts, or leave blank for original units."), "");
        using Key = GncOptionMultichoiceKeyType;
        GncMultichoiceOptionChoices sources {{"before", N_("Last price on or before period end"), Key::STRING},
                                             {"nearest", N_("Nearest price"), Key::STRING},
                                             {"latest", N_("Latest price"), Key::STRING}};
        gnc_register_multichoice_option (db.get (), general, price_source, "g", N_("Price to use when converting amounts."),
                                         "before", std::move (sources));
        auto editor = new GncOptionsDialog (_("Native Report Preview"), parent);
        editor->set_apply_cb (apply, nullptr);
        editor->set_close_cb (close_editor, nullptr);
        editor->build_contents (db.release ());
    }
    catch (const std::exception& error)
    {
        show_error (parent, error.what ());
    }
}
