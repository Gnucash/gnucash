// SPDX-License-Identifier: GPL-2.0-or-later
#include "book.hpp"
#include <clocale>
#include <filesystem>
#include <iostream>
#include <memory>
#include <unistd.h>

struct Engine
{
    Engine ()
    {
        gnc_engine_init (0, nullptr);
    }
    ~Engine ()
    {
        gnc_engine_shutdown ();
    }
};

int
main (int argc, char **argv)
try
{
    std::setlocale (LC_ALL, "");
    std::string file, account, search;
    bool snapshot = false;
    for (int i = 1; i < argc; ++i)
    {
        std::string a = argv[i];
        if (a == "--help" || a == "-h")
        {
            std::cout << "gnucash-tui [-a ACCOUNT] [--search TEXT] [--snapshot] BOOK\nRead-only "
                         "local book browser. Press ? for keys.\n";
            return 0;
        }
        if (a == "--snapshot")
            snapshot = true;
        else if ((a == "-a" || a == "--search") && i + 1 < argc)
            (a == "-a" ? account : search) = argv[++i];
        else if (!a.empty () && a.front () != '-' && file.empty ())
            file = a;
        else
            throw std::runtime_error ("Invalid arguments. See --help.");
    }
    if (file.empty () || !std::filesystem::is_regular_file (file))
        throw std::runtime_error ("Expected a local GnuCash file. See --help.");
    if (!snapshot && (!isatty (0) || !isatty (1)))
        throw std::runtime_error ("Interactive terminal required. Use --snapshot for plain text.");
    auto path = std::filesystem::canonical (file);
    Engine engine;
    std::unique_ptr<QofSession, decltype (&qof_session_destroy)> session (
        qof_session_new (qof_book_new ()), qof_session_destroy);
    auto check = [&] (std::string step)
    {
        auto code = qof_session_get_error (session.get ());
        if (code != ERR_BACKEND_NO_ERR)
        {
            auto msg = qof_session_get_error_message (session.get ());
            throw std::runtime_error (step + " failed (" + std::to_string (code) + ") "
                                      + (msg ? msg : ""));
        }
    };
    qof_session_begin (session.get (), path.c_str (), SESSION_READ_ONLY);
    check ("Open");
    qof_session_load (session.get (), nullptr);
    check ("Load");
    auto root = gnc_book_get_root_account (qof_session_get_book (session.get ()));
    if (!root)
        throw std::runtime_error ("Book has no root account");
    return browse (root, path.filename ().string (), account, search, snapshot);
}
catch (const std::exception &e)
{
    std::cerr << "gnucash-tui: " << e.what () << '\n';
    return 1;
}
