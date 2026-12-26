// SPDX-License-Identifier: GPL-2.0-or-later
// Read the data in report-core.scm's report-template-serialize-internal
// and options.scm's generate-restore-forms. Never load or evaluate Scheme.
#include "report.hpp"
#include <boost/json.hpp>
#include <charconv>
#include <algorithm>
#include <cstdio>
#include <memory>
#include <iostream>
#include <set>
#include <stdexcept>
#include <string_view>
#include <glib/gstdio.h>

namespace gnc::report
{
namespace
{
using View = std::string_view;
using Error = std::invalid_argument;

// A cursor over one bounded input buffer. Only the generated grammar below
// is accepted. Quoted values, comments and strings cannot introduce forms.
struct Reader
{
    View rest;

    View token ()
    {
        while (true)
        {
            while (!rest.empty () && g_ascii_isspace (rest.front ()))
                rest.remove_prefix (1);
            if (rest.empty () || rest.front () != ';')
                break;
            rest.remove_prefix (std::min (rest.size (), rest.find ('\n')));
        }
        if (rest.empty ())
            return {};
        auto input = rest;
        auto c = rest.front ();
        rest.remove_prefix (1);
        if (c == '"')
        {
            while (!rest.empty ())
            {
                c = rest.front ();
                rest.remove_prefix (1);
                if (c == '"')
                    return input.substr (0, input.size () - rest.size ());
                if (c == '\\' && !rest.empty ())
                    rest.remove_prefix (1);
            }
            throw Error ("Unterminated saved report string");
        }
        if (c != '(' && c != ')' && c != '\'')
            rest.remove_prefix (std::min (rest.size (), rest.find_first_of ("()'\"; \t\r\n")));
        return input.substr (0, input.size () - rest.size ());
    }

    bool accept (View pattern)
    {
        Reader probe {*this}, expected {pattern};
        for (auto part = expected.token (); !part.empty (); part = expected.token ())
            if (probe.token () != part)
                return false;
        rest = probe.rest;
        return true;
    }

    void expect (View pattern)
    {
        if (!accept (pattern))
            throw Error ("Unsupported saved report form, expected " + std::string (pattern));
    }

    std::string string ()
    {
        auto s = token ();
        if (s.size () < 2 || s.front () != '"')
            throw Error ("Expected a string literal");
        std::string result;
        for (size_t i = 1; i + 1 < s.size (); ++i)
        {
            if (s[i] != '\\')
                result += s[i];
            else
                switch (s[++i])
                {
                case '"': case '\\': result += s[i]; break;
                case 'n': result += '\n'; break;
                case 't': result += '\t'; break;
                case 'r': result += '\r'; break;
                default: throw Error ("Unsupported string escape");
                }
        }
        return result;
    }

    // Isolate a complete form before inspecting it so that unsupported
    // templates do not hide later reports. No recursion on user input.
    Reader form ()
    {
        auto input = rest;
        expect ("(");
        int depth = 1;
        while (depth)
        {
            auto t = token ();
            if (t.empty ())
                throw Error ("Truncated report form");
            if (t == "(" && ++depth > 128)
                throw Error ("Excessive report nesting");
            if (t == ")")
                --depth;
        }
        return {input.substr (0, input.size () - rest.size ())};
    }
};

struct Saved
{
    std::string guid, name, parent, problem;
    Options options;
};

std::string
date_value (Reader& in)
{
    in.expect ("'(");
    auto type = in.token ();
    in.expect (".");
    auto value = in.token ();
    in.expect (")");
    if (type == "relative")
        return "relative:" + std::string (value);
    time64 seconds {};
    auto end = value.data () + value.size ();
    auto parsed = std::from_chars (value.data (), end, seconds);
    if (type != "absolute" || parsed.ec != std::errc {} || parsed.ptr != end)
        throw Error ("Invalid saved date");
    g_autoptr(GDateTime) date = g_date_time_new_from_unix_local (seconds);
    if (!date || g_date_time_get_year (date) < 1400)
        throw Error ("Saved date out of range");
    g_autofree gchar* iso = g_date_time_format (date, "%Y-%m-%d");
    return iso;
}

bool
boolean (Reader& in)
{
    if (in.accept ("#t"))
        return true;
    in.expect ("#f");
    return false;
}

void
convert (Reader generator, Saved& saved, const Options& defaults)
{
    auto& options = saved.options;
    const auto& def = lookup (saved.parent);
    options.report = def.name;
    const bool transactions = options.report == "transactions";
    const bool balance = options.report == "balance-sheet";
    if (saved.parent != def.guid || (!transactions && !balance && options.report != "pnl"))
        throw Error ("Unsupported template " + saved.parent);

    generator.expect ("(define (options-gen) (let ((options (gnc:report-template-new-options/report-guid");
    if (generator.string () != saved.parent)
        throw Error ("Template GUID mismatch");
    generator.string ();
    generator.expect (")) (new-embedded-report-ids '()))");

    if (transactions)
    {
        options.transaction_filters.emplace ();
        options.transaction_sort.emplace ();
    }
    options.title = saved.name;
    bool convert_currency = false;
    std::string price_source;
    std::set<std::pair<std::string, std::string>> seen;
    while (!generator.accept ("options))"))
    {
        generator.expect ("(let ((option (gnc:lookup-option options");
        auto section = generator.string ();
        auto name = generator.string ();
        if (!seen.emplace (section, name).second)
            throw Error ("Duplicate option " + section + "/" + name);
        generator.expect ("))) ((lambda (o) (if o (gnc:option-set-value o");
        if (section == "General" && name == "Start Date")
            options.start = date_value (generator);
        else if (section == "General" && name == "End Date")
            options.ends.push_back (date_value (generator));
        else if (section == "General" && name == "Report name")
            options.title = generator.string ();
        else if (transactions && section == "Accounts" && name == "Accounts")
        {
            generator.expect ("'(");
            while (!generator.accept (")"))
                options.account_guids.push_back (generator.string ());
        }
        else if (transactions && section == "Display" && name == "Grand Total")
            options.transaction_sort->grand_total = boolean (generator);
        else if (transactions && section == "Sorting")
        {
            auto& sort = *options.transaction_sort;
            View suffix = name;
            bool primary = suffix.substr (0, 8) == "Primary ";
            if (!primary && suffix.substr (0, 10) != "Secondary ")
                throw Error ("Unsupported option " + section + "/" + name);
            suffix.remove_prefix (primary ? 8 : 10);
            auto& key = primary ? sort.primary : sort.secondary;
            if (suffix == "Subtotal")
                key.subtotal = boolean (generator);
            else
            {
                generator.expect ("'");
                if (suffix == "Key")
                    key.key = generator.token ();
                else if (suffix == "Sort Order")
                    key.order = generator.token ();
                else if (suffix == "Subtotal for Date Key")
                    key.interval = generator.token ();
                else
                    throw Error ("Unsupported option " + section + "/" + name);
            }
        }
        else if (transactions && section == "Filter")
        {
            auto& filters = *options.transaction_filters;
            generator.expect ("'");
            if (name == "Reconciled Status")
                filters.reconcile = generator.token ();
            else if (name == "Void Transactions")
                filters.voids = generator.token ();
            else if (name == "Closing transactions")
                filters.closing = generator.token ();
            else
                throw Error ("Unsupported option " + section + "/" + name);
        }
        else if (!transactions && section == "Display" && name == "Include accounts with zero total balances")
            options.omit_zero = !boolean (generator);
        else if (!transactions && section == "Commodities" && name == "Common Currency")
            convert_currency = boolean (generator);
        else if (!transactions && section == "Commodities" && name == "Report's currency")
            options.currency = generator.string ();
        else if (!transactions && section == "Commodities" && name == "Price Source")
        {
            generator.expect ("'");
            auto source = generator.token ();
            if (source != "pricedb-before" && source != "pricedb-nearest" && source != "pricedb-latest")
                throw Error ("Unsupported price source");
            price_source = source.substr (8);
        }
        else
            throw Error ("Unsupported option " + section + "/" + name);
        generator.expect ("))) option))");
    }
    if (!generator.token ().empty ())
        throw Error ("Unexpected generator content");
    if (transactions && options.account_guids.empty ())
        throw Error ("Transaction report requires an explicit account selection");
    if (convert_currency)
    {
        if (options.currency.empty ())
            options.currency = defaults.currency;
        if (options.currency.empty ())
            throw Error ("Supply the original report currency with --currency");
        options.price_source = price_source.empty () ? "nearest" : price_source;
    }
    else if (!options.currency.empty () || !price_source.empty ())
        throw Error ("Currency settings without Common Currency");

    // The serializer omits unchanged dates. Their defaults are the user's
    // accounting period, which cannot be inferred from saved-reports-2.8.
    if (options.ends.empty () || options.ends.front () == "relative:end-prev-fin-year")
        options.ends = defaults.ends;
    if (balance)
        options.start.clear (); // Single-column balance sheets only use End Date.
    else if (options.start.empty () || options.start == "relative:start-prev-fin-year")
        options.start = defaults.start;
    if (options.ends.empty () || (!balance && options.start.empty ()))
        throw Error (balance ? "Specify --end for the accounting period" :
                              "Supply missing accounting period boundaries with --start and --end");
    periods (options);
}

Saved
read_saved (Reader in, const Options& defaults)
{
    in.expect ("(let ()");
    auto generator = in.form ();
    in.expect ("(gnc:define-report 'version 1 'name");
    Saved saved;
    saved.name = in.string ();
    in.expect ("'report-guid");
    saved.guid = in.string ();
    if (saved.guid.size () != 32 || saved.guid.find_first_not_of ("0123456789abcdef") != std::string::npos)
        throw Error ("Invalid saved report GUID");
    in.expect ("'parent-type");
    saved.parent = in.string ();
    in.expect ("'options-generator options-gen 'menu-path (list gnc:menuname-custom) "
               "'renderer (gnc:report-template-renderer/report-guid");
    if (in.string () != saved.parent)
        throw Error ("Renderer GUID mismatch");
    in.string ();
    in.expect (")))");
    if (!in.token ().empty ())
        throw Error ("Unexpected report content");
    try
    {
        convert (generator, saved, defaults);
    }
    catch (const Error& error)
    {
        saved.problem = error.what ();
    }
    return saved;
}
}

int
migrate (const std::string& file, const std::string& guid, const Options& defaults, const std::string& output)
{
    try
    {
        if (file.empty () || (guid.empty () && !output.empty ()) || defaults.ends.size () > 1)
            throw Error ("Specify saved-reports-2.8, optionally --name SAVED-GUID and --output-file NEW.json");
        constexpr size_t limit = 16 * 1024 * 1024;
        std::unique_ptr<FILE, int (*) (FILE*)> fp {g_fopen (file.c_str (), "rb"), std::fclose};
        if (!fp)
            throw Error ("Cannot open saved reports");
        std::string input;
        char buffer[8192];
        while (auto n = std::fread (buffer, 1, sizeof buffer, fp.get ()))
        {
            if (input.size () + n > limit)
                throw Error ("Saved reports exceed 16 MiB");
            input.append (buffer, n);
        }
        if (std::ferror (fp.get ()) || !g_utf8_validate (input.data (), input.size (), nullptr))
            throw Error ("Unreadable saved reports or invalid UTF-8");
        Reader reader {input};
        std::set<std::string> ids;
        boost::json::array inventory;
        Saved selected;
        while (true)
        {
            auto probe = reader;
            if (probe.token ().empty ())
                break;
            auto saved = read_saved (reader.form (), defaults);
            if (!ids.insert (saved.guid).second)
                throw Error ("Duplicate saved report GUID");
            if (guid.empty ())
                inventory.emplace_back (boost::json::object {{"guid", saved.guid}, {"name", saved.name},
                    {"parent", saved.parent}, {"problem", saved.problem}});
            else if (saved.guid == guid)
                selected = std::move (saved);
        }
        if (guid.empty ())
            std::cout << boost::json::serialize (inventory) << '\n';
        else
        {
            if (selected.guid.empty ())
                throw Error ("Unknown saved report GUID");
            if (!selected.problem.empty ())
                throw Error (selected.problem);
            if (output.empty ())
                std::cout << serialize (selected.options) << '\n';
            else
                save_config (output, selected.options);
        }
        return std::cout ? 0 : 1;
    }
    catch (const std::exception& error)
    {
        std::cerr << error.what () << '\n';
        return 1;
    }
}
}
