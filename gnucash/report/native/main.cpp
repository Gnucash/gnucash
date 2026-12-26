// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <iostream>
#include <stdexcept>

int main (int argc, char** argv)
{
    using namespace gnc::report;
    if (argc == 2 && std::string (argv[1]) == "--list")
    {
        for (const auto& def : registry ())
            std::cout << def.name << '\t' << def.guid << '\t' << def.title << '\n';
        return 0;
    }
    if (argc < 3)
    {
        std::cerr << "Usage: gnc-native-report --list\n"
                     "       gnc-native-report NAME BOOK [--start DATE] [--end DATE ...] [--omit-zero] [--account-guid GUID ...]\n"
                     "       [--stylesheet plain|compact|ledger] [--currency CODE] [--price-source before|nearest|latest]\n"
                     "       gnc-native-report --config FILE BOOK\n"
                     "       Output: [--format html|text|csv|json] [--output NEW_FILE] or --print-config\n";
        return argc == 2 && std::string (argv[1]) == "--help" ? 0 : 1;
    }
    try
    {
        Options options;
        bool config = std::string (argv[1]) == "--config";
        if (config)
        {
            if (argc < 4)
                throw std::invalid_argument ("Missing book");
            options = load_config (argv[2]);
        }
        else
            options.report = argv[1];
        const char* book = argv[config ? 3 : 2];
        std::string format = "text", output;
        bool print = false;
        for (int i = config ? 4 : 3; i < argc; ++i)
        {
            std::string arg = argv[i];
            auto value = [&]()
            {
                if (++i >= argc)
                    throw std::invalid_argument ("Missing value for " + arg);
                return argv[i];
            };
            if (arg == "--format") format = value ();
            else if (arg == "--output") output = value ();
            else if (arg == "--print-config") print = true;
            else if (!config && arg == "--stylesheet") options.stylesheet = value ();
            else if (!config && arg == "--account-guid") options.account_guids.emplace_back (value ());
            else if (!config && arg == "--currency") options.currency = value ();
            else if (!config && arg == "--price-source") options.price_source = value ();
            else if (!config && arg == "--start") options.start = value ();
            else if (!config && arg == "--end") options.ends.emplace_back (value ());
            else if (!config && arg == "--omit-zero") options.omit_zero = true;
            else throw std::invalid_argument ("Unexpected argument " + arg);
        }
        if (print)
        {
            if (!output.empty ())
            {
                save_config (output, options);
                return 0;
            }
            std::cout << serialize (options) << '\n';
            return 0;
        }
        gnc_engine_init (0, nullptr);
        auto result = run (book, options, format, output);
        gnc_engine_shutdown ();
        return result;
    }
    catch (const std::exception& error)
    {
        std::cerr << error.what () << '\n';
        return 1;
    }
}
