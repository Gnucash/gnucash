// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <glib/gstdio.h>
#include <qof.h>
#include <cerrno>
#include <cstdio>
#include <iostream>
#include <memory>
#include <stdexcept>

namespace gnc::report
{
namespace
{
void
check_session (QofSession* session)
{
    auto error = qof_session_get_error (session);
    if (error != ERR_BACKEND_NO_ERR)
    {
        auto reason = qof_session_get_error_message (session);
        throw std::runtime_error ("Cannot load book (" + std::to_string (error) + "): " + (reason ? reason : ""));
    }
}

class FileBuffer final : public std::streambuf
{
    FILE* m_file;
    char m_buffer[16384];
public:
    explicit FileBuffer (FILE* file) : m_file (file) { setp (m_buffer, m_buffer + sizeof m_buffer); }
    int sync () override
    {
        auto count = static_cast<size_t> (pptr () - pbase ());
        if (std::fwrite (m_buffer, 1, count, m_file) != count)
            return -1;
        setp (m_buffer, m_buffer + sizeof m_buffer);
        return 0;
    }
    int_type overflow (int_type c) override
    {
        if (sync () != 0)
            return traits_type::eof ();
        return traits_type::eq_int_type (c, traits_type::eof ()) ? traits_type::not_eof (c) : sputc (traits_type::to_char_type (c));
    }
};

template<typename Writer>
void
write_new_file (const std::string& output, Writer write)
{
    // Exclusive creation prevents truncating an existing book or a hard link to it.
    std::unique_ptr<FILE, int (*) (FILE*)> fp {g_fopen (output.c_str (), "wbx"), std::fclose};
    if (!fp)
        throw std::runtime_error ("Cannot create report: " + std::string (g_strerror (errno)));
    try
    {
        FileBuffer buffer (fp.get ());
        std::ostream out (&buffer);
        write (out);
        if (!out.flush () || std::fclose (fp.release ()) != 0)
            throw std::runtime_error ("Cannot finish writing report");
    }
    catch (...)
    {
        fp.reset ();
        g_remove (output.c_str ());
        throw;
    }
}
}

void
save_config (const std::string& filename, const Options& options)
{
    auto json = serialize (options);
    write_new_file (filename, [&](std::ostream& out) { out << json << '\n'; });
}

int
run (const std::string& file, const Options& options, const std::string& format, const std::string& output)
{
    try
    {
        Report report {options};
        if (file.empty ())
            throw std::invalid_argument ("Missing book filename");
        std::unique_ptr<QofSession, decltype (&qof_session_destroy)> session {qof_session_new (qof_book_new ()), qof_session_destroy};
        qof_session_begin (session.get (), file.c_str (), SESSION_READ_ONLY);
        check_session (session.get ());
        qof_session_load (session.get (), nullptr);
        check_session (session.get ());
        auto book = qof_session_get_book (session.get ());
        // A failed XML load can replace the book and discard the backend
        // even on engine versions that clear the corresponding error.
        if (!book || !qof_session_get_backend (session.get ()) || qof_book_empty (book))
            throw std::runtime_error ("Book is empty or failed to load");
        if (output.empty ())
        {
            report.render (book, format, std::cout);
            if (!std::cout.flush ())
                throw std::runtime_error ("Cannot flush report");
            return 0;
        }
        write_new_file (output, [&](std::ostream& out) { report.render (book, format, out); });
        return 0;
    }
    catch (const std::exception& error)
    {
        std::cerr << error.what () << '\n';
        return 1;
    }
}
}
