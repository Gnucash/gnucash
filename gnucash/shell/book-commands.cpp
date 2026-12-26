// SPDX-License-Identifier: GPL-2.0-or-later
// The book's command catalogue and its argument forms.
#include "book.hpp"

#include <algorithm>
#include <array>

namespace gnc::shell::book
{
const std::vector<std::string> statuses{"open", "paid", "draft", "posted", "overdue", "week"};

namespace
{
const std::vector<std::string> periods{
    "all", "today", "yesterday", "this-week", "last-week", "this-month", "last-month",
    "this-quarter", "last-quarter", "this-year", "last-year"};

Plan app_plan (std::string repr, std::any data)
{
    Plan plan{Op::app, std::move (repr)};
    plan.data = std::move (data);
    return plan;
}

std::array<int, 3> iso (const std::string& s)
{
    if (s.size () != 10 || s[4] != '-' || s[7] != '-'
        || !all_digits (s.substr (0, 4)) || !all_digits (s.substr (5, 2))
        || !all_digits (s.substr (8, 2)))
        throw ShellError{"Expected YYYY-MM-DD."};
    return {std::stoi (s.substr (0, 4)), std::stoi (s.substr (5, 2)), std::stoi (s.substr (8, 2))};
}

Unit unit_named (const std::string& s)
{
    return s == "week" ? Unit::week : s == "month" ? Unit::month
        : s == "quarter" ? Unit::quarter : s == "year" ? Unit::year : Unit::day;
}

DateSpec date_spec (const std::vector<std::string>& args)
{
    using Type = DateSpec::Type;
    DateSpec spec;
    if (args.empty ())
        return spec;
    if (args.size () == 1
        && (args[0] == "period" || args[0] == "<period>" || args[0] == "[period]"))
        throw ShellError{"Replace period with dates, e.g. last-month or 2025-01-01 2025-01-31."
                         " Try help period."};
    const bool digit = args.size () == 1 && args[0][0] >= '0' && args[0][0] <= '9';
    if (args.size () == 2 || digit)
    {
        const auto a = iso (args[0]);
        spec.type = Type::span;
        spec.y = a[0];
        spec.m = a[1];
        spec.d = a[2];
        if (args.size () == 2)
            spec.end = iso (args[1]);
        return spec;
    }
    if (args.size () != 1)
        throw ShellError{"Expected a period or YYYY-MM-DD [YYYY-MM-DD]."};
    const auto name = unique (args[0], periods);
    if (name == "all") spec.type = Type::all;
    else if (name == "today") spec.type = Type::today;
    else if (name == "yesterday") spec.type = Type::yesterday;
    else
    {
        spec.type = name.rfind ("this-", 0) == 0 ? Type::this_ : Type::last;
        spec.unit = unit_named (name.substr (name.find ('-') + 1));
    }
    return spec;
}

Plan period_plan (const DateSpec& spec)
{
    Plan plan{Op::period, "(period " + spec.repr () + ")"};
    plan.data = std::optional<DateSpec>{spec};
    return plan;
}

Plan parse_period (const std::vector<std::string>& words)
{
    using Type = DateSpec::Type;
    std::vector<std::string> args;
    for (const auto& w : words)
        args.push_back (fold (w));
    if (args.empty ())
        throw ShellError{"Try period month, period 2025-06 or period all."};
    DateSpec spec;
    if (args.size () == 1)
    {
        const auto& s = args[0];
        if (s == "auto")
        {
            spec.type = Type::automatic;
            return period_plan (spec);
        }
        if (s == "week" || s == "month" || s == "quarter" || s == "year")
        {
            spec.type = Type::calendar;
            spec.unit = unit_named (s);
            return period_plan (spec);
        }
        if (s.size () == 7 && s[4] == '-' && all_digits (s.substr (0, 4))
            && all_digits (s.substr (5)))
        {
            spec.type = Type::month;
            spec.y = std::stoi (s.substr (0, 4));
            spec.m = std::stoi (s.substr (5));
            return period_plan (spec);
        }
    }
    return period_plan (date_spec (args));
}

Plan query_plan (const ListingPlan& subject, const DateSpec& spec)
{
    return app_plan ("(query " + subject.repr () + " " + spec.repr () + ")", QueryCmd{subject, spec});
}

ListingPlan::Type command_default_type (const Command& e)
{
    if (auto subject = std::any_cast<ListingPlan> (&e.data))
        return subject->type;
    return command_documents (e) ? ListingPlan::Type::documents : ListingPlan::Type::register_;
}

// Say which dates a query uses without a period, then how to choose one.
void date_help (const Command& e, const Frame& frame, const std::string& prefix)
{
    const auto mode = listing_default (command_default_type (e), interactive_terminal ());
    std::string uses = "the latest month with activity";
    if (mode == "all")
        uses = "all dates";
    else if (mode == "inherit")
    {
        const auto plan = std::static_pointer_cast<const ListingPlan> (frame.listing);
        if (plan && (plan->type == ListingPlan::Type::account
                     || plan->type == ListingPlan::Type::register_))
        {
            const auto window = std::static_pointer_cast<const DateWindow> (frame.window);
            uses = window ? shell_range (window->period) : "all dates";
        }
    }
    say ("Without a period, this query uses " + uses + ".");
    period_help (prefix);
}

FormRef accounts_form ()
{
    static const auto form = named_form (
        "[<name>]", [](const Command&) { return app_plan ("(accounts)", AccountsCmd{}); },
        [](const Command&, const Frame&)
        {
            say ("Type accounts to list top-level accounts or accounts Expenses:Auto"
                 " to open a path.");
        });
    return form;
}

FormRef owners_form ()
{
    static const auto form = named_form (
        "[<name-or-id>]",
        [](const Command& e)
        {
            return app_plan ("(owners " + e.subject + ")", OwnersCmd{e.subject});
        },
        [](const Command& e, const Frame&)
        {
            say ("Type part of a name or ID, e.g. " + e.name + " 123.");
        });
    return form;
}

FormRef documents_form ()
{
    static const auto form = []
    {
        Form f;
        f.params = "[<id> | status <status> | date <period>]";
        f.parse = [](const Commands&, const Command& e,
                     const std::vector<std::string>& args) -> Plan
        {
            ListingPlan subject{ListingPlan::Type::documents};
            subject.kinds = {e.subject};
            auto usage = [&e] { return ShellError{"Usage: " + e.usage ()}; };
            // Only full filter keywords are reserved. IDs can look like dates.
            if (args.empty ())
                return query_plan (subject, {});
            if (equal_ci (args[0], "status"))
            {
                if (args.size () != 2) throw usage ();
                subject.status = unique (args[1], statuses);
                return query_plan (subject, {});
            }
            if (equal_ci (args[0], "date"))
            {
                if (args.size () < 2) throw usage ();
                return query_plan (subject, date_spec ({args.begin () + 1, args.end ()}));
            }
            const auto name = join (args, " ");
            return {Op::enter, "(enter " + e.subject + " \"" + name + "\")", e.subject, name};
        };
        f.complete = [](const Commands&, const Command& e, const std::vector<std::string>& args,
                        const Matches& matches, const Directory& directory)
            -> std::vector<std::string>
        {
            const auto& word = args.back ();
            const auto first = fold (args[0]);
            if (args.size () == 2 && first == "status") return matches (word, statuses);
            if (args.size () == 2 && first == "date") return matches (word, periods);
            if (args.size () > 1 && (first == "date" || first == "status")) return {};
            std::vector<std::string> words{"date", "status"};
            for (auto& name : directory (e.subject))
                words.push_back (std::move (name));
            return matches (join (args, " "), words);
        };
        f.help = [](const Command& e, const Frame& frame)
        {
            say ("Use " + e.name + " 123 to search IDs containing 123 or " + e.name
                 + " status open to list open items.");
            status_help ();
            date_help (e, frame, e.name + " date");
        };
        return std::make_shared<const Form> (std::move (f));
    } ();
    return form;
}

FormRef dated_form ()
{
    static const auto form = []
    {
        Form f;
        f.params = "[period]";
        f.parse = [](const Commands&, const Command& e, const std::vector<std::string>& args)
        {
            return query_plan (std::any_cast<const ListingPlan&> (e.data), date_spec (args));
        };
        f.complete = [](const Commands&, const Command&, const std::vector<std::string>& args,
                        const Matches& matches, const Directory&)
        {
            return args.size () == 1 ? matches (args[0], periods) : std::vector<std::string>{};
        };
        f.help = [](const Command& e, const Frame& frame) { date_help (e, frame, e.name); };
        return std::make_shared<const Form> (std::move (f));
    } ();
    return form;
}

FormRef register_form ()
{
    static const auto form = []
    {
        Form f;
        f.params = "[period] [tree]";
        f.parse = [](const Commands&, const Command&, const std::vector<std::string>& args)
        {
            const bool tree = !args.empty () && equal_ci (args.back (), "tree");
            const auto spec = date_spec ({args.begin (), args.end () - (tree ? 1 : 0)});
            return app_plan (std::string{"(register "} + spec.repr () + " "
                             + (tree ? "#t)" : "#f)"), RegisterCmd{spec, tree});
        };
        f.complete = [](const Commands&, const Command&, const std::vector<std::string>& args,
                        const Matches& matches, const Directory&)
        {
            if (args.size () == 1)
            {
                std::vector<std::string> words{"tree"};
                words.insert (words.end (), periods.begin (), periods.end ());
                return matches (args[0], words);
            }
            std::vector<std::string> prior;
            for (size_t i = 0; i + 1 < args.size (); ++i)
                prior.push_back (fold (args[i]));
            date_spec (prior);
            return matches (args.back (), {"tree"});
        };
        f.help = [](const Command& e, const Frame& frame)
        {
            say ("Each row is one split. Type its number to open the transaction.");
            say ("Append tree to include subaccounts, e.g. register last-month tree.");
            date_help (e, frame, e.name);
        };
        return std::make_shared<const Form> (std::move (f));
    } ();
    return form;
}

FormRef period_form ()
{
    static const auto form = []
    {
        Form f;
        f.params = "<range>";
        f.example = "month";
        f.parse = [](const Commands&, const Command&, const std::vector<std::string>& args)
        {
            return parse_period (args);
        };
        f.complete = [](const Commands&, const Command&, const std::vector<std::string>& args,
                        const Matches& matches, const Directory&)
        {
            std::vector<std::string> words{"auto", "week", "month", "quarter", "year"};
            words.insert (words.end (), periods.begin (), periods.end ());
            return args.size () == 1 ? matches (args[0], words) : std::vector<std::string>{};
        };
        return std::make_shared<const Form> (std::move (f));
    } ();
    return form;
}

FormRef find_form ()
{
    static const auto form = []
    {
        Form f;
        f.params = "<text>";
        f.example = "text";
        f.parse = [](const Commands&, const Command& e, const std::vector<std::string>& args)
        {
            if (args.empty ())
                throw ShellError{"Usage: " + e.usage ()};
            const auto term = fold (join (args, " "));
            return app_plan ("(find \"" + term + "\")", FindCmd{term});
        };
        f.help = [](const Command&, const Frame& frame)
        {
            say (std::string{"Try find repair. Search "}
                 + (as_row (*frame.room).kind == Kind::account
                    ? "this account only" : "the whole book") + ".");
        };
        return std::make_shared<const Form> (std::move (f));
    } ();
    return form;
}
}

// ---------------------------------------------------------------- Help

void period_help (const std::string& prefix)
{
    auto presets = [](const std::string& start)
    {
        std::vector<std::string> found;
        for (const auto& p : periods)
            if (p.rfind (start, 0) == 0)
                found.push_back (p);
        return join (found, "  ");
    };
    say ("Replace <period> with a preset or dates in YYYY-MM-DD format.");
    say ("  " + prefix + " this-month    From the first of this month through today");
    say ("  " + prefix + " last-month    The entire previous calendar month");
    say ("  " + prefix + " 2025-01-01    From 1 January 2025 through today");
    say ("  " + prefix + " 2025-01-01 2025-01-31    Both dates included");
    say ("  " + prefix + " all           All dates");
    say ("Weeks start on Monday.");
    say ("  Through today   " + presets ("this-"));
    say ("  Full periods    " + presets ("last-"));
    say ("  Other choices   all  today  yesterday");
    say ("Browse whole periods with period week, month, quarter, year or 2025-01.");
    say ("Use < and > to step. Use << and >> to skip empty periods.");
    say ("Use period all for all dates, or period auto for the latest active month.");
    say ("Open a dated listing first. A period change applies only to that listing.");
    say ("A register inherits the account overview's dates.");
}

void status_help ()
{
    say ("  Status: " + join (statuses, ", ") + " (week means due this week).");
}

bool command_documents (const Command& e) { return e.form == documents_form (); }
bool command_dated (const Command& e)
{
    return e.form == documents_form () || e.form == dated_form () || e.form == register_form ();
}

// ---------------------------------------------------------------- Catalogue

Commands commands (Kind kind, const std::string& owner, const std::vector<Link>& links,
                   bool history, bool sibling, const std::string& period_mode,
                   const std::function<bool (const std::string&)>& available)
{
    using Type = ListingPlan::Type;
    static const auto help = help_form ({"period"}, "period");
    Menu menu;
    auto dated = [&menu](const char* name, const char* label, Type type,
                         std::vector<std::string> kinds = {})
    {
        ListingPlan subject{type};
        subject.kinds = std::move (kinds);
        menu.add (name, label, dated_form (), {}, subject);
    };
    auto directories = [&](std::initializer_list<const char*> kinds, const char* label,
                           const FormRef& form)
    {
        for (const std::string k : kinds)
            if (available (k))
                menu.add (k + "s", label, form, k);
    };
    menu.add ("accounts", "List or open an account", accounts_form (), "account");
    directories ({"customer", "vendor", "employee", "job"}, "List owners or open one",
                 owners_form ());
    directories ({"invoice", "bill", "voucher", "credit"}, "List, open or filter",
                 documents_form ());
    menu.add ("find", "Search descriptions", find_form ());
    menu.local ();
    if (kind == Kind::account)
    {
        menu.simple ("account", "List direct subaccounts. Type a number to open one.",
                     app_plan ("(children)", ChildrenCmd{}));
        menu.add ("register", "List transaction splits, including subaccounts with tree",
                  register_form ());
    }
    else if (kind == Kind::owner)
    {
        dated ("documents", "List this owner's documents and payments by date.",
               Type::owner_documents, {"invoice", "bill", "credit", "voucher", "payment"});
        dated ("payments", "List this owner's payments, newest first.",
               Type::owner_documents, {"payment"});
        dated ("latest", "Latest payment", Type::latest_payment);
        if (owner == "job")
            menu.simple ("owner", "Show job owner", app_plan ("(end-owner)", EndOwnerCmd{}));
        dated ("balance", "Owner balance", Type::balance);
        dated ("statement", "Show opening balance, postings, payments and closing balance"
               " by currency.", Type::statement);
    }
    // A link carries its command name, description and lazy target.
    for (const auto& link : links)
        menu.simple (link.name, link.label,
                     {Op::follow, "(follow " + link.name + ")", link.name});
    if (!period_mode.empty ())
        menu.add ("period", "Change this listing's dates. Try period 2025-06 or period all.",
                  period_form ());
    if (period_mode == "bounded")
    {
        auto move = [&menu](const char* name, const char* label, DateSpec::Type type, int n)
        {
            DateSpec spec;
            spec.type = type;
            spec.n = n;
            Plan plan{type == DateSpec::Type::step ? Op::step : Op::skip, spec.repr ()};
            plan.data = std::optional<DateSpec>{spec};
            menu.simple (name, label, std::move (plan));
        };
        move ("<", "Previous period", DateSpec::Type::step, -1);
        move (">", "Next period", DateSpec::Type::step, 1);
        move ("<<", "Previous period with activity", DateSpec::Type::skip, -1);
        move (">>", "Next period with activity", DateSpec::Type::skip, 1);
    }
    history_commands (menu, sibling, history);
    if (kind != Kind::book)
        menu.simple ("up", "Parent object", {Op::up, "(up)"});
    menu.global ();
    if (history || kind != Kind::book)
        menu.simple ("home", "Book root", {Op::home, "(home)"});
    shell_commands (menu, help, "period");
    return menu.entries ();
}
}
