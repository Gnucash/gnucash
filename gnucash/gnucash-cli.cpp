/*
 * gnucash-cli.cpp -- The command line entry point for GnuCash
 *
 * Copyright (C) 2020 Geert Janssens <geert@kobaltwit.be>
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License as
 * published by the Free Software Foundation; either version 2 of
 * the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>
 */
#include <config.h>

#ifdef __MINGW32__
#include <Windows.h>
#include <fcntl.h>
#endif

#include "gnucash-commands.hpp"
#include "native/report.hpp"
#include "gnucash-core-app.hpp"

#include <glib/gi18n.h>
#include <gnc-engine.h>
#include <gnc-prefs.h>

#include <boost/locale.hpp>
#include <boost/optional.hpp>
#ifdef __MINGW32__
#include <boost/nowide/args.hpp>
#endif
#include <iostream>

namespace bl = boost::locale;

/* This static indicates the debugging module that this .o belongs to.  */
[[maybe_unused]] static QofLogModule log_module = GNC_MOD_GUI;

namespace Gnucash {

    class GnucashCli : public CoreApp
    {
    public:
        GnucashCli (const char* app_name);
        void parse_command_line (int argc, char **argv);
        int start (int argc, char **argv);
    private:
        void configure_program_options (void);

        std::vector<std::string> m_quotes_cmd;
        boost::optional <std::string> m_namespace;
        bool m_verbose = false;
        gnc::report::Options m_native;
        boost::optional<std::string> m_native_config;
        bool m_print_config = false;
        int native_report ();

        boost::optional <std::string> m_report_cmd;
        boost::optional <std::string> m_report_name;
        boost::optional <std::string> m_export_type;
        boost::optional <std::string> m_output_file;
    };

}

Gnucash::GnucashCli::GnucashCli (const char *app_name) : Gnucash::CoreApp (app_name)
{
    configure_program_options();
}

void
Gnucash::GnucashCli::parse_command_line (int argc, char **argv)
{
    Gnucash::CoreApp::parse_command_line (argc, argv);

    if (!m_log_to_filename || m_log_to_filename->empty())
        m_log_to_filename = "stderr";

    if (m_namespace)
        gnc_prefs_set_namespace_regexp (m_namespace->c_str());
}

// Define command line options specific to gnucash-cli.
void
Gnucash::GnucashCli::configure_program_options (void)
{
    bpo::options_description quotes_options(_("Price Quotes Retrieval Options"));
    quotes_options.add_options()
        ("quotes,Q", bpo::value<std::vector<std::string>> (&m_quotes_cmd)->multitoken(),
     _("Execute price quote related commands. The following commands are supported.\n\n"
       "  info: \tShow Finance::Quote version and exposed quote sources.\n"
       "   get: \tFetch current quotes for all foreign currencies and stocks in the given GnuCash datafile.\n"
       "  dump: \tFetch current quotes for specified currencies or stocks from a specified namespace and print the results to the console.\n"
       "        \tThis must be followed with a source and one or more symbols, unless the source is \"currency\" in which case it must be followed with two or more symbols, the first of which is the currency in which exchange rates for the rest will be quoted.\n"))
    ("namespace", bpo::value (&m_namespace),
     _("Regular expression determining which namespace commodities will be retrieved for when using the get command"))
     ("verbose,V", bpo::bool_switch (&m_verbose),
      _("When using the dump command list all of the parameters Finance::Quote returns for the symbol instead of the ones that Gnucash requires."));

    m_opt_desc_display->add (quotes_options);
    m_opt_desc_all.add (quotes_options);

    bpo::options_description report_options(_("Report Generation Options"));
    report_options.add_options()
    ("report,R", bpo::value (&m_report_cmd),
     _("Execute report related commands. The following commands are supported.\n\n"
     "  migrate: \tInspect saved-reports-2.8 or convert one saved GUID with --name.\n"
     "  native: \tRun a native report by name or GUID. Omit --name to list.\n"
     "  list: \tLists available reports.\n"
     "  show: \tDescribe the options modified in the named report. A datafile \
may be specified to describe some saved options.\n"
     "  run: \tRun the named report in the given GnuCash datafile.\n"))
    ("report-config", bpo::value (&m_native_config), _("Read a native report configuration from JSON"))
    ("print-config", bpo::bool_switch (&m_print_config), _("Write native report settings as JSON and exit"))
    ("start", bpo::value (&m_native.start), _("Native report start (YYYY-MM-DD)"))
    ("end", bpo::value (&m_native.ends)->composing (), _("Native report end (YYYY-MM-DD), repeat for more columns"))
    ("account-guid", bpo::value (&m_native.account_guids)->composing (), _("Select a native detail account by GUID. Repeat for multiple accounts."))
    ("currency", bpo::value (&m_native.currency), _("Native statement or chart currency (e.g. AUD)"))
    ("price-source", bpo::value (&m_native.price_source), _("Native price source (before, nearest or latest)"))
    ("stylesheet", bpo::value (&m_native.stylesheet), _("Native HTML stylesheet (plain, compact or ledger)"))
    ("omit-zero", bpo::bool_switch (&m_native.omit_zero), _("Hide zero balances in native reports"))
    ("name", bpo::value (&m_report_name),
     _("Name of the report to run\n"))
    ("export-type", bpo::value (&m_export_type),
     _("Specify export type\n"))
    ("output-file", bpo::value (&m_output_file),
     _("Output file for report\n"));
    m_opt_desc_display->add (report_options);
    m_opt_desc_all.add (report_options);

}

static int
list_native_reports ()
{
    for (const auto& def : gnc::report::registry ())
        std::cout << def.name << '\t' << def.guid << '\t' << def.title << '\n';
    return std::cout ? 0 : 1;
}

int
Gnucash::GnucashCli::native_report ()
{
    try
    {
        if (m_native_config)
        {
            if (m_report_name || !m_native.account_guids.empty () || m_opt_map.count ("start") || m_opt_map.count ("end") ||
                m_opt_map.count ("currency") || m_opt_map.count ("price-source") || m_opt_map.count ("stylesheet") || m_native.omit_zero)
                throw std::invalid_argument (_("Report settings cannot override --report-config."));
            m_native = gnc::report::load_config (*m_native_config);
        }
        else if (m_report_name)
            m_native.report = *m_report_name;
        else
            return list_native_reports ();
        if (m_print_config)
        {
            if (m_output_file)
            {
                gnc::report::save_config (*m_output_file, m_native);
                return 0;
            }
            std::cout << gnc::report::serialize (m_native) << '\n';
            return std::cout ? 0 : 1;
        }
        return gnc::report::run (m_file_to_load.value_or (""), m_native,
                                 m_export_type.value_or ("html"), m_output_file.value_or (""));
    }
    catch (const std::exception& error)
    {
        std::cerr << error.what () << '\n';
        return 1;
    }
}

int
Gnucash::GnucashCli::start ([[maybe_unused]] int argc, [[maybe_unused]] char **argv)
{
    Gnucash::CoreApp::start();

    if (m_report_cmd && *m_report_cmd == "migrate")
    {
        if (m_native_config || m_print_config || m_native.omit_zero || m_export_type || !m_quotes_cmd.empty () ||
            !m_native.account_guids.empty () || m_opt_map.count ("price-source") || m_opt_map.count ("stylesheet"))
        {
            std::cerr << _("Migration only accepts --name, --start, --end, --currency and --output-file.") << '\n';
            return 1;
        }
        return gnc::report::migrate (m_file_to_load.value_or (""), m_report_name.value_or (""),
                                     m_native, m_output_file.value_or (""));
    }
#ifdef GNC_WITHOUT_GUILE
    if (m_report_cmd && (*m_report_cmd == "run" || *m_report_cmd == "show" || *m_report_cmd == "list"))
    {
        if (*m_report_cmd == "list")
            return list_native_reports ();
        if (!m_report_name && !m_native_config)
        {
            std::cerr << _("Specify --name or --report-config.") << '\n';
            return 1;
        }
        m_print_config = m_print_config || *m_report_cmd == "show";
        m_report_cmd = std::string {"native"};
    }
#endif
    if ((!m_report_cmd || *m_report_cmd != "native") &&
        (m_native_config || m_print_config || m_native.omit_zero || !m_native.account_guids.empty () || m_opt_map.count ("start") ||
         m_opt_map.count ("end") || m_opt_map.count ("currency") || m_opt_map.count ("price-source") || m_opt_map.count ("stylesheet")))
    {
        std::cerr << _("Native report settings require --report native.") << '\n';
        return 1;
    }

    if (!m_quotes_cmd.empty())
    {
        if (m_quotes_cmd.front() == "info")
        {
            return Gnucash::check_finance_quote ();
        }
        else if (m_quotes_cmd.front() == "get")
        {
            if (!m_file_to_load && m_quotes_cmd.size() == 2)
                m_file_to_load = m_quotes_cmd[1];

            if (!m_file_to_load || m_file_to_load->empty())
            {
                std::cerr << bl::translate("Missing data file parameter") << "\n\n"
                << *m_opt_desc_display.get() << std::endl;
                return 1;
            }
            else
                return Gnucash::add_quotes (m_file_to_load);
        }
        else if (m_quotes_cmd.front() == "dump")
        {
            if (m_quotes_cmd.size() < 3 ||
                (m_quotes_cmd[1] == "currency" &&
                 m_quotes_cmd.size() < 4))
            {
                std::cerr << bl::translate("Not enough information for quotes dump") << std::endl;
                return 1;
            }
            auto source = m_quotes_cmd[1];
            m_quotes_cmd.erase(m_quotes_cmd.begin(), m_quotes_cmd.begin() + 2);
            return Gnucash::report_quotes(source.c_str(), m_quotes_cmd,
                                          m_verbose);
        }
        else
        {
            std::cerr << bl::format (bl::translate("Unknown quotes command '{1}'")) % m_quotes_cmd.front() << "\n\n"
                      << *m_opt_desc_display.get() << std::endl;
            return 1;
        }
    }

    if (m_report_cmd)
    {
        if (*m_report_cmd == "native")
            return native_report ();
#ifndef GNC_WITHOUT_GUILE
        if (*m_report_cmd == "run")
        {
            if (!m_file_to_load || m_file_to_load->empty())
            {
                std::cerr << _("Missing data file parameter") << "\n\n"
                          << *m_opt_desc_display.get() << std::endl;
                return 1;
            }
            else
                return Gnucash::run_report(m_file_to_load, m_report_name,
                                           m_export_type, m_output_file);
        }

        // The command "list" does *not* test&pass the m_file_to_load
        // argument because the reports are global rather than
        // per-file objects. In the future, saved reports may be saved
        // into the datafile, therefore one will need to be specified
        // for loading.
        else if (*m_report_cmd == "list")
                return Gnucash::report_list ();

        // The command "show" does test&pass the m_file_to_load
        // argument, and will attempt to load datafile prior to
        // describing report. If loading fails, it will continue
        // showing report options.
        else if (*m_report_cmd == "show")
            if (!m_report_name || m_report_name->empty())
            {
                std::cerr << _("Missing --name parameter") << "\n\n"
                          << *m_opt_desc_display.get() << std::endl;
                return 1;
            }
            else
                return Gnucash::report_show (m_file_to_load, m_report_name);
        else
#endif
        {
            std::cerr << bl::format (std::string{_("Unknown report command '{1}'")}) % *m_report_cmd << "\n\n"
                      << *m_opt_desc_display.get();
            return 1;
        }
    }

    std::cerr << _("Missing command or option") << "\n\n"
              << *m_opt_desc_display.get() << std::endl;

    return 1;
}

int
main(int argc, char **argv)
{
    const char *app_name = PROJECT_NAME "-cli";
    Gnucash::GnucashCli application (app_name);
#ifdef __MINGW32__
    boost::nowide::args a(argc, argv); // Fix arguments - make them UTF-8
#endif
    application.parse_command_line (argc, argv);
    return application.start (argc, argv);
}
