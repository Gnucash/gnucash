// SPDX-License-Identifier: GPL-2.0-or-later
// Make a disposable SQLite copy of the sample book for CLI regression tests.
#include <gnc-engine.h>
#include <qof.h>
#include <memory>

static bool
copy_book (const char* xml, const char* database)
{
    using Session = std::unique_ptr<QofSession, decltype (&qof_session_destroy)>;
    Session source {qof_session_new (qof_book_new ()), qof_session_destroy};
    Session target {qof_session_new (qof_book_new ()), qof_session_destroy};
    qof_session_begin (source.get (), xml, SESSION_READ_ONLY);
    if (qof_session_get_error (source.get ()))
        return false;
    qof_session_load (source.get (), nullptr);
    if (qof_session_get_error (source.get ()) || qof_book_empty (qof_session_get_book (source.get ())))
        return false;
    qof_session_begin (target.get (), database, SESSION_NEW_STORE);
    if (qof_session_get_error (target.get ()))
        return false;
    qof_session_swap_data (source.get (), target.get ());
    qof_book_mark_session_dirty (qof_session_get_book (target.get ()));
    qof_session_save (target.get (), nullptr);
    return qof_session_get_error (target.get ()) == ERR_BACKEND_NO_ERR;
}

int main (int argc, char** argv)
{
    gnc_engine_init (0, nullptr);
    bool ok = argc == 3 && copy_book (argv[1], argv[2]);
    gnc_engine_shutdown ();
    return ok ? 0 : 1;
}
