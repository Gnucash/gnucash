// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include "gnucash-query.hpp"
#include <Account.hpp>
#include <Transaction.h>
#include <Split.h>
#include <gnc-commodity.h>
#include <gnc-lot.h>
#include <gncInvoice.h>
#include <gncEntry.h>
#include <gncCustomer.h>
#include <gncVendor.h>
#include <gncEmployee.h>
#include <gncJob.h>
#include <gncOwner.h>
#include <gncAddress.h>
#include <gncBillTerm.h>
#include <gncTaxTable.h>
#include <qofinstance-p.h>
#include <algorithm>
#include <charconv>
#include <memory>
#include <unordered_set>
#include <cstdlib>
#include <sstream>
#ifdef GNC_QUERY_READLINE
#include <readline/readline.h>
#include <readline/history.h>
#endif
#include <qof.h>
#include <gnc-session.h>
#include <gnc-ui-util.h>
#include <iostream>
#include <stdexcept>
#ifdef _WIN32
#include <io.h>
#else
#include <unistd.h>
#endif

namespace gnc::query
{
namespace
{
bool terminal ()
{
#ifdef _WIN32
    return _isatty (0) && _isatty (1);
#else
    return isatty (0) && isatty (1);
#endif
}

struct Session
{
    QofSession* handle = gnc_get_current_session ();
    ~Session () { gnc_clear_current_session (); }

    void check () const
    {
        auto error = qof_session_get_error (handle);
        if (error == ERR_BACKEND_NO_ERR)
            return;
        auto message = qof_session_get_error_message (handle);
        throw std::runtime_error ("Book error " + std::to_string (error) +
                                  (message ? std::string (" ") + message : ""));
    }
};

using Object = QofInstance*;
using Text = std::string;
using Error = std::runtime_error;

struct Command
{
    const char *word, *alias, *type;
};

constexpr Command commands[] {
    {"accounts", "a", GNC_ID_ACCOUNT}, {"transactions", "t", GNC_ID_TRANS},
    {"splits", "s", GNC_ID_SPLIT}, {"payments", "p", GNC_ID_TRANS},
    {"customers", "cu", GNC_ID_CUSTOMER}, {"vendors", "v", GNC_ID_VENDOR},
    {"employees", "emp", GNC_ID_EMPLOYEE}, {"jobs", "j", GNC_ID_JOB},
    {"documents", "doc", GNC_ID_INVOICE}, {"invoices", "i", GNC_ID_INVOICE},
    {"bills", "b", GNC_ID_INVOICE}, {"vouchers", "vo", GNC_ID_INVOICE},
    {"credits", "cr", GNC_ID_INVOICE}, {"entries", "en", GNC_ID_ENTRY},
    {"lots", "lt", GNC_ID_LOT}, {"terms", "bt", GNC_ID_BILLTERM},
    {"taxtables", "tt", GNC_ID_TAXTABLE}
};

Text take (char* p)
{
    std::unique_ptr<char, decltype (&g_free)> owned {p, g_free};
    return p ? p : "";
}

Text clean (const char* p)
{
    Text s = p ? p : "";
    for (auto& c : s)
        if (static_cast<unsigned char> (c) < 32 || c == 127) c = ' ';
    return s;
}

Text number (gnc_numeric n) { return take (gnc_numeric_to_string (n)); }
Text account (Account* a) { return a ? clean (take (gnc_account_get_full_name (a)).c_str ()) : ""; }
Text currency (gnc_commodity* c) { return c ? clean (gnc_commodity_get_mnemonic (c)) : ""; }

// Copy the static print buffer immediately. Use explicit commodity codes
// so that e.g. AUD and USD remain distinguishable in the same transaction.
Text formatted (gnc_numeric n, GNCPrintAmountInfo info)
{
    auto text = clean (xaccPrintAmount (n, info));
    if (info.commodity) text += " " + clean (gnc_commodity_get_mnemonic (info.commodity));
    return text;
}

void print_amounts (Split* s)
{
    auto c = xaccTransGetCurrency (xaccSplitGetParent (s));
    std::cout << "Amount " << formatted (xaccSplitGetAmount (s), gnc_split_amount_print_info (s, FALSE))
              << "\tValue " << formatted (xaccSplitGetValue (s), gnc_commodity_print_info (c, FALSE));
}

GncOwner owner_of (Object o)
{
    GncOwner owner {};
    qofOwnerSetEntity (&owner, o);
    return owner;
}

// Compute the displayed calendar day once per match. Zero denotes an unposted document.
unsigned posted (Object o)
{
    GDate d {};
    if (GNC_IS_SPLIT (o)) o = QOF_INSTANCE (xaccSplitGetParent (GNC_SPLIT (o)));
    if (GNC_IS_TRANS (o)) d = xaccTransGetDatePostedGDate (GNC_TRANS (o));
    if (GNC_IS_INVOICE (o) && gncInvoiceIsPosted (GNC_INVOICE (o)))
    {
        auto date = gncInvoiceGetDatePosted (GNC_INVOICE (o));
        if (date != INT64_MAX) gnc_gdate_set_time64 (&d, date);
    }
    return g_date_valid (&d) ? g_date_get_julian (&d) : 0;
}

Text date (unsigned julian)
{
    if (!julian) return "unposted";
    GDate d {};
    g_date_set_julian (&d, julian);
    char buf[32];
    g_snprintf (buf, sizeof buf, "%04d-%02d-%02d", g_date_get_year (&d),
                g_date_get_month (&d), g_date_get_day (&d));
    return buf;
}

Text label (Object o)
{
    if (GNC_IS_ACCOUNT (o)) return account (GNC_ACCOUNT (o));
    if (GNC_IS_TRANS (o)) return clean (xaccTransGetDescription (GNC_TRANS (o)));
    if (GNC_IS_SPLIT (o)) return clean (xaccSplitGetMemo (GNC_SPLIT (o)));
    if (GNC_IS_ENTRY (o)) return clean (gncEntryGetDescription (GNC_ENTRY (o)));
    if (GNC_IS_LOT (o)) return clean (gnc_lot_get_title (GNC_LOT (o)));
    if (GNC_IS_BILLTERM (o)) return clean (gncBillTermGetName (GNC_BILLTERM (o)));
    if (GNC_IS_TAXTABLE (o)) return clean (gncTaxTableGetName (GNC_TAXTABLE (o)));
    if (GNC_IS_INVOICE (o))
    {
        auto doc = GNC_INVOICE (o);
        return clean (gncInvoiceGetTypeString (doc)) + " " + clean (gncInvoiceGetID (doc)) +
               " " + clean (gncOwnerGetName (gncInvoiceGetOwner (doc)));
    }
    auto owner = owner_of (o);
    return clean (gncOwnerGetID (&owner)) + " " + clean (gncOwnerGetName (&owner));
}

struct Row
{
    Object object;
    unsigned day;
};

void print (Row row, bool detail = false)
{
    auto o = row.object;
    if (row.day || GNC_IS_INVOICE (o)) std::cout << date (row.day) << '\t';
    if (GNC_IS_SPLIT (o))
    {
        auto s = GNC_SPLIT (o);
        std::cout << clean (xaccTransGetDescription (xaccSplitGetParent (s))) << '\t'
                  << account (xaccSplitGetAccount (s)) << '\t';
        if (detail)
        {
            print_amounts (s);
            std::cout << "\tReconcile " << xaccSplitGetReconcile (s);
        }
        else std::cout << number (xaccSplitGetAmount (s));
        std::cout << '\t' << label (o);
    }
    else std::cout << label (o);
    if (GNC_IS_INVOICE (o))
    {
        auto doc = GNC_INVOICE (o);
        auto c = gncInvoiceGetCurrency (doc);
        auto money = [c](gnc_numeric n) { return formatted (n, gnc_commodity_print_info (c, FALSE)); };
        auto total = gncInvoiceGetTotal (doc);
        std::cout << '\t' << (detail ? money (total) : number (total) + " " + currency (c));
        if (auto lot = gncInvoiceGetPostedLot (doc))
        {
            auto due = gnc_numeric_abs (gnc_lot_get_balance (lot));
            std::cout << "\tOutstanding " << (detail ? money (due) : number (due));
        }
        if (detail)
        {
            std::cout << "\n  Tax " << money (gncInvoiceGetTotalTax (doc))
                      << "  " << clean (gncInvoiceGetNotes (doc));
            for (auto i = gncInvoiceGetEntries (doc); i; i = i->next)
                std::cout << "\n  " << label (QOF_INSTANCE (i->data));
        }
    }
    if (GNC_IS_ENTRY (o))
    {
        auto e = GNC_ENTRY (o);
        auto qty = gncEntryGetQuantity (e);
        std::cout << "\tQty " << (detail ? formatted (qty, gnc_default_share_print_info ()) : number (qty));
        auto price = [detail](GncInvoice* doc, gnc_numeric n) {
            if (!detail || !doc) return number (n);
            return formatted (n, gnc_commodity_print_info (gncInvoiceGetCurrency (doc), FALSE));
        };
        if (auto a = gncEntryGetInvAccount (e))
            std::cout << '\t' << account (a) << " " << price (gncEntryGetInvoice (e), gncEntryGetInvPrice (e));
        if (auto a = gncEntryGetBillAccount (e))
            std::cout << '\t' << account (a) << " " << price (gncEntryGetBill (e), gncEntryGetBillPrice (e));
    }
    if (detail)
    {
        if (GNC_IS_TRANS (o))
            for (auto i = xaccTransGetSplitList (GNC_TRANS (o)); i; i = i->next)
            {
                auto s = GNC_SPLIT (i->data);
                std::cout << "\n  " << account (xaccSplitGetAccount (s)) << '\t';
                print_amounts (s);
                std::cout << '\t' << clean (xaccSplitGetMemo (s));
            }
        if (GNC_IS_ACCOUNT (o) || GNC_IS_LOT (o))
        {
            auto lot = GNC_IS_LOT (o) ? GNC_LOT (o) : nullptr;
            auto a = lot ? gnc_lot_get_account (lot) : GNC_ACCOUNT (o);
            auto balance = lot ? gnc_lot_get_balance (lot) : xaccAccountGetBalance (a);
            std::cout << "\n  Balance " << formatted (balance, gnc_account_print_info (a, FALSE));
        }
        auto owner = owner_of (o);
        if (gncOwnerIsValid (&owner))
        {
            std::cout << "\n  " << currency (gncOwnerGetCurrency (&owner))
                      << (gncOwnerGetActive (&owner) ? " active" : " inactive");
            if (auto addr = gncOwnerGetAddr (&owner))
                std::cout << " " << clean (gncAddressGetEmail (addr));
        }
        char buf[GUID_ENCODING_LENGTH + 1];
        guid_to_string_buff (qof_instance_get_guid (o), buf);
        std::cout << "\n  GUID " << buf;
    }
    std::cout << '\n';
}

bool matches (Object o, const Text& cmd)
{
    if (cmd == "payments") return xaccTransGetTxnType (GNC_TRANS (o)) == TXN_TYPE_PAYMENT;
    if (!GNC_IS_INVOICE (o) || cmd == "documents") return true;
    auto doc = GNC_INVOICE (o);
    if (cmd == "credits") return gncInvoiceGetIsCreditNote (doc);
    auto type = gncInvoiceGetType (doc);
    return (cmd == "invoices" && type == GNC_INVOICE_CUST_INVOICE) ||
           (cmd == "bills" && type == GNC_INVOICE_VEND_INVOICE) ||
           (cmd == "vouchers" && type == GNC_INVOICE_EMPL_INVOICE);
}

using Objects = std::vector<Object>;

Objects all (QofBook* book, const char* type)
{
    Objects result;
    if (g_str_equal (type, GNC_ID_ACCOUNT))
        gnc_account_foreach_descendant (gnc_book_get_root_account (book),
            [&](Account* a) { result.push_back (QOF_INSTANCE (a)); });
    else
        qof_collection_foreach (qof_book_get_collection (book, type),
            [](Object o, gpointer data) { static_cast<Objects*> (data)->push_back (o); }, &result);
    return result;
}

Objects related (QofBook* book, Object parent, const Command& c)
{
    Objects result;
    std::unordered_set<Object> seen;
    auto add = [&](Object o) {
        if (o && g_str_equal (o->e_type, c.type) && seen.insert (o).second)
            result.push_back (o);
    };
    auto type = [&](const char* id) { return g_str_equal (c.type, id); };
    auto from_split = [&](Split* s) {
        if (type (GNC_ID_SPLIT)) add (QOF_INSTANCE (s));
        if (type (GNC_ID_TRANS)) add (QOF_INSTANCE (xaccSplitGetParent (s)));
        if (type (GNC_ID_ACCOUNT)) add (QOF_INSTANCE (xaccSplitGetAccount (s)));
        if (type (GNC_ID_LOT)) add (QOF_INSTANCE (xaccSplitGetLot (s)));
    };
    if (GNC_IS_ACCOUNT (parent))
    {
        auto a = GNC_ACCOUNT (parent);
        if (type (GNC_ID_ACCOUNT))
        {
            auto children = gnc_account_get_children_sorted (a);
            for (auto i = children; i; i = i->next) add (QOF_INSTANCE (i->data));
            g_list_free (children);
        }
        else for (auto s : xaccAccountGetSplits (a)) from_split (s);
    }
    else if (GNC_IS_SPLIT (parent)) from_split (GNC_SPLIT (parent));
    else if (GNC_IS_TRANS (parent) || GNC_IS_LOT (parent))
    {
        auto txn = GNC_IS_TRANS (parent) ? GNC_TRANS (parent) : nullptr;
        auto lot = txn ? nullptr : GNC_LOT (parent);
        if (type (GNC_ID_INVOICE))
            add (QOF_INSTANCE (txn ? gncInvoiceGetInvoiceFromTxn (txn) : gncInvoiceGetInvoiceFromLot (lot)));
        auto splits = txn ? xaccTransGetSplitList (txn) : gnc_lot_get_split_list (lot);
        for (auto i = splits; i; i = i->next) from_split (GNC_SPLIT (i->data));
    }
    else if (GNC_IS_INVOICE (parent))
    {
        auto doc = GNC_INVOICE (parent);
        auto lot = gncInvoiceGetPostedLot (doc);
        add (qofOwnerGetOwner (gncInvoiceGetOwner (doc)));
        add (QOF_INSTANCE (lot));
        add (QOF_INSTANCE (gncInvoiceGetPostedAcc (doc)));
        add (QOF_INSTANCE (gncInvoiceGetTerms (doc)));
        for (auto i = gncInvoiceGetEntries (doc); i; i = i->next) add (QOF_INSTANCE (i->data));
        if (g_str_equal (c.word, "payments") && lot)
        {
            for (auto i = gnc_lot_get_split_list (lot); i; i = i->next)
            {
                auto txn = xaccSplitGetParent (GNC_SPLIT (i->data));
                add (QOF_INSTANCE (txn));
                if (xaccTransGetTxnType (txn) != TXN_TYPE_LINK) continue;
                for (auto j = xaccTransGetSplitList (txn); j; j = j->next)
                {
                    auto other = xaccSplitGetLot (GNC_SPLIT (j->data));
                    if (!other || other == lot || gncInvoiceGetInvoiceFromLot (other)) continue;
                    for (auto k = gnc_lot_get_split_list (other); k; k = k->next)
                        from_split (GNC_SPLIT (k->data));
                }
            }
        }
        else if (auto txn = gncInvoiceGetPostedTxn (doc))
        {
            add (QOF_INSTANCE (txn));
            if (type (GNC_ID_SPLIT))
                for (auto i = xaccTransGetSplitList (txn); i; i = i->next) from_split (GNC_SPLIT (i->data));
        }
    }
    else if (GNC_IS_ENTRY (parent))
    {
        auto e = GNC_ENTRY (parent);
        add (QOF_INSTANCE (gncEntryGetInvoice (e)));
        add (QOF_INSTANCE (gncEntryGetBill (e)));
        add (QOF_INSTANCE (gncEntryGetInvAccount (e)));
        add (QOF_INSTANCE (gncEntryGetBillAccount (e)));
    }
    else if (GNC_IS_OWNER (parent))
    {
        if (GNC_IS_JOB (parent)) add (qofOwnerGetOwner (gncJobGetOwner (GNC_JOB (parent))));
        if (type (GNC_ID_JOB) || type (GNC_ID_INVOICE) || g_str_equal (c.word, "payments"))
            for (auto o : all (book, c.type))
            {
                GncOwner tmp {};
                const GncOwner* owner = nullptr;
                if (GNC_IS_JOB (o)) owner = gncJobGetOwner (GNC_JOB (o));
                if (GNC_IS_INVOICE (o)) owner = gncInvoiceGetOwner (GNC_INVOICE (o));
                if (GNC_IS_TRANS (o) && xaccTransGetTxnType (GNC_TRANS (o)) == TXN_TYPE_PAYMENT &&
                    gncOwnerGetOwnerFromTxn (GNC_TRANS (o), &tmp)) owner = &tmp;
                if (owner && (qofOwnerGetOwner (owner) == parent ||
                              qofOwnerGetOwner (gncOwnerGetEndOwner (owner)) == parent)) add (o);
            }
    }
    return result;
}

struct Shell
{
    QofBook* book;
    std::vector<Row> rows {};
    Text path = "gnc";

    Row selected (const Text& s) const
    {
        size_t n {};
        auto end = s.data () + s.size ();
        auto parsed = std::from_chars (s.data (), end, n);
        if (parsed.ec != std::errc {} || parsed.ptr != end || !n || n > rows.size ())
            throw Error ("Expected a valid row number");
        return rows[n - 1];
    }

    bool execute (const Text& line)
    {
        std::istringstream in (line);
        Text cmd, text;
        in >> cmd;
        std::getline (in >> std::ws, text);
        if (cmd == "quit" || cmd == "q") return false;
        if (cmd == "help" || cmd == "?")
        {
            for (const auto& c : commands) std::cout << c.alias << '\t' << c.word << '\n';
            std::cout << "collection [@N] [text]    sh show N    k slots N    q quit\n";
            return true;
        }
        if (cmd == "sh" || cmd == "show") { print (selected (text), true); return true; }
        if (cmd == "k" || cmd == "slots")
        {
            std::cout << take (qof_instance_kvp_as_string (selected (text).object)) << '\n';
            return true;
        }
        auto c = std::find_if (std::begin (commands), std::end (commands),
                               [&](auto& x) { return cmd == x.word || cmd == x.alias; });
        if (c == std::end (commands)) throw Error ("Unknown command. Try ?");
        cmd = c->word;
        Object parent = nullptr;
        Text text_ref;
        if (!text.empty () && text.front () == '@')
        {
            std::istringstream ref (text.substr (1));
            ref >> text_ref;
            parent = selected (text_ref).object;
            text.clear ();
            std::getline (ref >> std::ws, text);
        }
        if (text.size () >= 2 && text.front () == '"' && text.back () == '"')
            text = text.substr (1, text.size () - 2);
        auto needle = take (g_utf8_casefold (text.c_str (), -1));
        auto objects = parent ? related (book, parent, *c) : all (book, c->type);
        if (parent)
        {
            auto name = label (parent);
            if (GNC_IS_ACCOUNT (parent)) name = clean (xaccAccountGetName (GNC_ACCOUNT (parent)));
            if (GNC_IS_INVOICE (parent)) name = clean (gncInvoiceGetID (GNC_INVOICE (parent)));
            if (name.empty ()) name = text_ref;
            path += ":" + name;
        }
        else path = "gnc";
        path += "/";
        path += c->alias;
        rows.clear ();
        for (auto o : objects)
        {
            if (!matches (o, cmd)) continue;
            if (!needle.empty () && take (g_utf8_casefold (label (o).c_str (), -1)).find (needle) == Text::npos)
                continue;
            rows.push_back ({o, posted (o)});
        }
        if (g_str_equal (c->type, GNC_ID_TRANS) || g_str_equal (c->type, GNC_ID_SPLIT) ||
            g_str_equal (c->type, GNC_ID_INVOICE))
            std::sort (rows.begin (), rows.end (), [](Row a, Row b) {
                if (a.day != b.day)
                {
                    if (!a.day || !b.day) return b.day == 0; // Drafts last.
                    return a.day < b.day;
                }
                return guid_compare (qof_instance_get_guid (a.object), qof_instance_get_guid (b.object)) < 0;
            });
        size_t n = 0;
        for (auto row : rows) { std::cout << ++n << '\t'; print (row); }
        if (rows.empty ()) std::cout << "(empty)\n";
        return true;
    }
};
void progress (const char*, double percent)
{
    if (percent >= 0 && percent <= 100)
        std::cerr << "\rLoading " << static_cast<int> (percent) << "%  ";
}
}

int run (const std::string& file, const std::vector<std::string>& commands)
try
{
    const bool interactive = commands.empty () && terminal ();
    gnc_set_account_separator (":");
    Session session;
    if (!session.handle)
        throw std::runtime_error ("Could not initialise session");
    qof_session_begin (session.handle, file.c_str (), SESSION_READ_ONLY);
    session.check ();
    qof_session_load (session.handle, interactive ? progress : nullptr);
    if (interactive)
        std::cerr << '\n';
    session.check ();
    Shell shell {qof_session_get_book (session.handle)};
    size_t index = 0;
    while (true)
    {
        std::string line;
        if (!commands.empty ())
        {
            if (index == commands.size ())
                break;
            line = commands[index++];
        }
        else
        {
#ifdef GNC_QUERY_READLINE
            if (interactive)
            {
                std::unique_ptr<char, decltype (&std::free)> input {readline ((shell.path + "> ").c_str ()), std::free};
                if (!input) break;
                line = input.get ();
                if (!line.empty ()) add_history (input.get ());
            }
            else
#else
            if (interactive) std::cerr << shell.path << "> ";
#endif
            if (!std::getline (std::cin, line))
                break;
        }
        auto first = line.find_first_not_of (" \r\t");
        if (first == std::string::npos || line[first] == '#')
            continue;
        line = line.substr (first, line.find_last_not_of (" \r\t") - first + 1);
        try
        {
            if (!shell.execute (line))
                break;
            std::cout.flush ();
        }
        catch (const std::exception& e)
        {
            if (!interactive)
                throw;
            std::cerr << e.what () << '\n';
        }
    }
    return std::cin.bad () || !std::cout ? 1 : 0;
}
catch (const std::exception& e)
{
    std::cerr << e.what () << '\n';
    return 1;
}
}
