// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <glib/gi18n.h>
#include <gtk/gtk.h>
#include <gnc-optiondb-impl.hpp>
#include <gnc-optiondb.h>
#include <gnc-ui-util.h>
#include "dialog-native-report.h"
#include "dialog-options.hpp"
#include "gnc-main-window.h"
#include "gnc-plugin-page-native-report.h"
#include <memory>
#include <utility>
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
constexpr auto stylesheet = N_("Style Sheet");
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
    options.stylesheet = db->lookup_string_option (general, stylesheet);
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
        auto window = gtk_window_get_transient_for (parent);
        gnc_main_window_open_page (GNC_MAIN_WINDOW (window), gnc_plugin_page_native_report_new (read_options (db)));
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
gnc_native_report_dialog (GtkWindow* parent, const char* guid)
{
    try
    {
        GncOptionDBPtr db {gnc_option_db_new ()};
        GncMultichoiceOptionChoices choices;
        for (const auto& def : gnc::report::registry ())
            choices.emplace_back (def.name, def.title, GncOptionMultichoiceKeyType::STRING);
        gnc_register_multichoice_option (db.get (), general, report_name, "a", N_("Choose a native report."),
                                         gnc::report::lookup (guid).name, std::move (choices));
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
        GncMultichoiceOptionChoices styles {{"plain", N_("Plain"), Key::STRING},
                                            {"compact", N_("Compact"), Key::STRING},
                                            {"ledger", N_("Ledger"), Key::STRING}};
        gnc_register_multichoice_option (db.get (), general, stylesheet, "h", N_("Style for display and printing."),
                                         "plain", std::move (styles));
        auto editor = new GncOptionsDialog (_("Native Report"), parent);
        gtk_window_set_transient_for (GTK_WINDOW (editor->get_widget ()), parent);
        editor->set_apply_cb (apply, nullptr);
        editor->set_close_cb (close_editor, nullptr);
        editor->build_contents (db.release ());
    }
    catch (const std::exception& error)
    {
        show_error (parent, error.what ());
    }
}
