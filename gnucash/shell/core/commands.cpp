// SPDX-License-Identifier: GPL-2.0-or-later
// Command descriptors, parsing, completion, help and diagnostics.
#include "shell-core.hpp"

#include <algorithm>
#include <set>

namespace gnc::shell
{
std::string Command::usage () const
{
    return form->params.empty () ? name : name + " " + form->params;
}

void Menu::add (std::string name, std::string label, FormRef form, std::string subject,
                std::any data)
{
    m_entries.push_back ({std::move (name), std::move (label), m_global, std::move (form),
                          Plan{Op::empty, "(empty)"}, std::move (subject), std::move (data)});
}

void Menu::simple (std::string name, std::string label, Plan plan)
{
    add (std::move (name), std::move (label), simple_form ());
    m_entries.back ().target = std::move (plan);
}

const Command* find_command (const Commands& entries, std::string_view name)
{
    for (const auto& e : entries)
        if (e.name == name)
            return &e;
    return nullptr;
}

std::string unique (const std::string& key, const std::vector<std::string>& words)
{
    for (const auto& w : words)
        if (equal_ci (key, w))
            return w;
    std::vector<std::string> many;
    for (const auto& w : words)
        if (prefix_ci (key, w))
            many.push_back (w);
    if (many.empty ())
        throw ShellError{"Unknown command or value '" + key + "'. Try help."};
    if (many.size () > 1)
        throw ShellError{"Ambiguous '" + key + "'. Choose " + join (many, ", ") + "."};
    return many.front ();
}

std::optional<int> index_number (std::string_view s)
{
    if (s.empty () || !all_digits (s))
        return {};
    int n = 0;
    for (char c : s)
        if (n < 100000000)          // no listing is this long
            n = n * 10 + (c - '0');
    return n;
}

static ShellError usage_error (const Command& e)
{
    return ShellError{"Usage: " + e.usage ()};
}

FormRef simple_form ()
{
    static const auto form = std::make_shared<const Form> (Form{
        "", "",
        [](const Commands&, const Command& e, const std::vector<std::string>& args)
        {
            if (!args.empty ()) throw usage_error (e);
            return e.target;
        }, {}, {}});
    return form;
}

FormRef named_form (std::string params, std::function<Plan (const Command&)> bare,
                    std::function<void (const Command&, const Frame&)> help)
{
    Form form;
    form.params = std::move (params);
    form.parse = [bare](const Commands&, const Command& e, const std::vector<std::string>& args)
    {
        if (args.empty ())
            return bare (e);
        const auto name = join (args, " ");
        Plan plan{Op::enter, "(enter " + e.subject + " \"" + name + "\")", e.subject, name};
        return plan;
    };
    form.complete = [](const Commands&, const Command& e, const std::vector<std::string>& args,
                       const Matches& matches, const Directory& directory)
    {
        return matches (join (args, " "), directory (e.subject));
    };
    form.help = std::move (help);
    return std::make_shared<const Form> (std::move (form));
}

const std::vector<Setting>& settings ()
{
    static const std::vector<Setting> table{
        {"verbosity", "brief", {"brief", "verbose", "superbrief"},
         "Describe first visits, every visit, or show data only."},
        {"screen", "auto", {"auto", "on", "off"},
         "Clear on navigation, before lists too, or never."},
        {"colour", "auto", {"auto", "on", "off"},
         "Respect NO_COLOR, enable colour, or disable it on terminals."}};
    return table;
}

Options default_settings ()
{
    Options options;
    for (const auto& s : settings ())
        options[s.name] = s.fallback;
    return options;
}

static std::vector<std::string> setting_names ()
{
    std::vector<std::string> names;
    for (const auto& s : settings ())
        names.push_back (s.name);
    return names;
}

static const Setting& find_setting (const std::string& name)
{
    for (const auto& s : settings ())
        if (s.name == name)
            return s;
    throw ShellError{"Unknown setting."};
}

static Plan parse_setting (const std::vector<std::string>& args)
{
    if (args.empty ())
        return {Op::show_settings, "(set)"};
    const auto name = unique (args[0], setting_names ());
    if (args.size () == 1)
        return {Op::show_settings, "(set \"" + name + "\")", name};
    if (args.size () > 2)
        throw ShellError{"Usage: set " + name + " <value>"};
    const auto value = unique (args[1], find_setting (name).values);
    return {Op::set, "(" + name + " " + value + ")", name, value};
}

static FormRef set_form ()
{
    Form form;
    form.params = "[setting] [value]";
    form.parse = [](const Commands&, const Command&, const std::vector<std::string>& args)
    {
        return parse_setting (args);
    };
    form.complete = [](const Commands&, const Command&, const std::vector<std::string>& args,
                       const Matches& matches, const Directory&) -> std::vector<std::string>
    {
        const auto& word = args.back ();
        if (args.size () == 1)
            return matches (word, setting_names ());
        if (args.size () == 2)
            return matches (word, find_setting (unique (fold (args[0]), setting_names ())).values);
        return {};
    };
    form.help = [](const Command&, const Frame&)
    {
        say ("Type set for current values or set NAME for choices.");
    };
    return std::make_shared<const Form> (std::move (form));
}

// A bare singular or abbreviation follows a local link.
static Command command_entry (const Commands& entries, std::string key, bool args)
{
    if (key == "?")
        key = "help";
    std::vector<std::string> names;
    for (const auto& e : entries)
        if (prefix_ci (key, e.name))
            names.push_back (e.name);
    std::string name;
    if (names.size () == 2 && names[0] == names[1] + "s")
        name = args ? names[0] : names[1];
    else if (names.size () == 2)
        name = unique (key, names);
    else
    {
        std::vector<std::string> all = names;
        name = unique (key, all);
    }
    const auto found = find_command (entries, name);
    if (!found)
        throw ShellError{"Unknown command or value '" + key + "'. Try help."};
    return *found;
}

FormRef help_form (std::vector<std::string> topics, std::string example)
{
    Form form;
    form.params = "[command]";
    form.parse = [topics, example](const Commands& entries, const Command& e,
                                   const std::vector<std::string>& args) -> Plan
    {
        if (args.empty ())
            return {Op::help, "(help)"};
        if (args.size () > 1)
            throw ShellError{"Usage: " + e.usage () + ". Try help " + example + "."};
        const auto word = fold (args[0]);
        if (word == "command" || word == "<command>" || word == "?")
            return {Op::help, "(help \"help\")", "help"};
        for (const auto& t : topics)
            if (word == t || word == "<" + t + ">" || word == "[" + t + "]")
                return {Op::help, "(help " + t + ")", t, "topic"};
        const auto& name = command_entry (entries, word, false).name;
        return {Op::help, "(help \"" + name + "\")", name};
    };
    form.complete = [topics](const Commands& entries, const Command&,
                             const std::vector<std::string>& args, const Matches& matches,
                             const Directory&) -> std::vector<std::string>
    {
        if (args.size () != 1)
            return {};
        auto words = topics;
        for (const auto& e : entries)
            words.push_back (e.name);
        return matches (args[0], words);
    };
    form.help = [](const Command&, const Frame&)
    {
        say ("Type help or ? to list commands available here.");
        say ("Replace command with a name from the menu, e.g. help find or ? find.");
        say ("Help shows usage without running the command.");
        say ("Square brackets mean optional. Replace words in angle brackets with values.");
    };
    return std::make_shared<const Form> (std::move (form));
}

void history_commands (Menu& menu, bool sibling, bool history)
{
    if (sibling)
    {
        menu.simple ("previous", "Open the previous row in the original list.",
                     {Op::sibling, "(sibling -1)", {}, {}, -1});
        menu.simple ("next", "Open the next row in the original list.",
                     {Op::sibling, "(sibling 1)", {}, {}, 1});
    }
    if (history)
        menu.simple ("back", "Previous view", {Op::back, "(back)"});
}

void shell_commands (Menu& menu, FormRef help, const std::string& topic)
{
    menu.simple ("look", "Repeat full description", {Op::look, "(look)"});
    menu.simple ("where", "Show location", {Op::where, "(where)"});
    menu.simple ("clear", "Redraw screen", {Op::clear, "(clear)"});
    menu.add ("set", "View or change settings", set_form ());
    menu.add ("help", "List commands or explain one."
              + (topic.empty () ? std::string{} : " Try help " + topic + "."), std::move (help));
    menu.simple ("quit", "Leave the shell", {Op::quit, "(quit)"});
}

std::vector<std::string> completions (const Commands& entries, const std::string& line,
                                      const std::string& text, const Directory& names)
{
    const auto text_length = length (text);
    const Matches matches = [text_length](const std::string& prefix,
                                          const std::vector<std::string>& choices)
    {
        std::vector<std::string> result;
        std::set<std::string> seen;
        const auto prefix_length = length (prefix);
        if (prefix_length < text_length)
            return result;
        const auto offset = prefix_length - text_length;
        for (const auto& s : choices)
        {
            const auto chars = decode (s);
            if (chars.size () > offset && prefix_ci (prefix, s) && seen.insert (s).second)
                result.push_back (encode (std::u32string_view{chars}.substr (offset)));
        }
        return result;
    };
    const Directory directory = names ? names
        : [](const std::string&) { return std::vector<std::string>{}; };
    try
    {
        auto words = tokenize (line);
        if (line.empty () || static_cast<unsigned char> (line.back ()) <= 0x20)
            words.emplace_back ();
        if (words.size () == 1)
        {
            std::vector<std::string> all;
            for (const auto& e : entries)
                all.push_back (e.name);
            return matches (words[0], all);
        }
        const auto& e = command_entry (entries, words[0], true);
        words.erase (words.begin ());
        return e.form->complete ? e.form->complete (entries, e, words, matches, directory)
                                : std::vector<std::string>{};
    }
    catch (const ShellError&)
    {
        return {};
    }
}

Plan parse_command (const Commands& entries, const std::string& line)
{
    if (length (line) > 4096)
        throw ShellError{"Command too long."};
    auto words = tokenize (line);
    if (words.empty ())
        return {Op::empty, "(empty)"};
    const auto key = words.front ();
    words.erase (words.begin ());
    // Exact spelling only. Keep diagnostics out of completion and prefix matching.
    if (equal_ci (key, "debug"))
    {
        if (words.empty ())
            return {Op::debug, "(debug)"};
        const auto topic = fold (words[0]);
        if (words.size () == 1 && (topic == "history" || topic == "rows" || topic == "commands"))
            return {Op::debug, "(debug \"" + topic + "\")", topic};
        throw ShellError{"Usage: debug [history | rows | commands]"};
    }
    if (words.empty ())
    {
        if (key == "[") return {Op::page, "(page -1)", {}, {}, -1};
        if (key == "]") return {Op::page, "(page 1)", {}, {}, 1};
        if (auto n = index_number (key))
            return {Op::row, "(row " + std::to_string (*n) + ")", {}, {}, *n};
    }
    const auto& e = command_entry (entries, key, !words.empty ());
    return e.form->parse (entries, e, words);
}

// ---------------------------------------------------------------- Help

std::string command_prompt (const std::string& title) { return title + "> "; }

static void menu_group (const Commands& entries, bool detailed)
{
    int used = 0, column = 0;
    const int limit = terminal_width ();
    auto size = [](const Command& e) { return static_cast<int> (length (e.usage ())); };
    if (detailed)
        for (const auto& e : entries)
            column = std::max (column, 2 + size (e));
    for (const auto& e : entries)
    {
        if (detailed)
        {
            const bool wrap = 2 + column + static_cast<int> (length (e.label)) > limit;
            say ("  " + style (Role::shortcut, e.usage ())
                 + (wrap ? std::string{"\n    "} : std::string (column - size (e), ' '))
                 + e.label);
        }
        else
        {
            const int n = 2 + size (e);
            if (used + n > limit)
            {
                say ();
                used = 0;
            }
            const auto name = style (Role::shortcut, e.name);
            out () << "  " << (e.form->params.empty () ? name : name + " " + e.form->params);
            used += n;
        }
    }
    if (!detailed)
        say ();
}

static void menu (App& app, const Frame& frame, const std::string& title,
                  const Commands& entries, bool detailed)
{
    if (interactive_terminal ())
        say (style (Role::separator, std::string (std::min (512, terminal_width ()), '-')));
    Commands global, local;
    for (const auto& e : entries)
        (e.global ? global : local).push_back (e);
    say (style (Role::heading, "Commands for " + app.menu_name (*frame.room, title)));
    if (frame.count ())
        say ("  " + (frame.count () == 1 ? std::string{"1"}
                     : "1-" + std::to_string (frame.count ()))
             + "  " + app.row_hint (frame));
    if (!local.empty ())
        menu_group (local, detailed);
    say (style (Role::heading, "Global Commands"));
    menu_group (global, detailed);
    if (detailed)
    {
        if (find_command (entries, "<"))
            say ("  < / > step through dates. << / >> skip empty periods.");
        say ("  [ / ] move between pages. Type a row number to open it.");
        app.menu_footer (entries);
    }
}

void show_settings (const Options& options, const std::string& key)
{
    for (const auto& s : settings ())
    {
        if (!key.empty () && s.name != key)
            continue;
        say ("  " + style (Role::shortcut, s.name) + std::string (12 - s.name.size (), ' ')
             + " " + options.at (s.name));
        say ("    " + join (s.values, " | "));
        if (!key.empty ())
            say ("    " + s.help);
    }
    say ("Usage: set " + (key.empty () ? std::string{"<setting>"} : key) + " <value>");
}

void show_help (App& app, const Frame& frame, const std::string& title,
                const Commands& entries, const std::string& topic)
{
    if (topic.empty ())
    {
        menu (app, frame, title, entries, true);
        return;
    }
    const auto entry = find_command (entries, topic);
    if (!entry)
        return;
    menu_group ({*entry}, true);
    if (entry->form->help)
        entry->form->help (*entry, frame);
    else if (entry->name == "back")
        say ("Return to the previous listing with its original numbering.");
    else
        app.command_help (*entry, frame);
}

std::string menu_text (App& app, const Frame& frame, const std::string& title,
                       const Commands& entries)
{
    std::string full;
    {
        Capture capture;
        menu (app, frame, title, entries, false);
        full = capture.str ();
    }
    const int width = terminal_width ();
    if (display_lines (full, width) + display_lines (command_prompt (title), width) + 3
        > terminal_height ())
        return "Commands for " + fit_text (title, std::max (1, width - 16))
            + "  ?\nGlobal Commands  help\n";
    return full;
}

// ---------------------------------------------------------------- Diagnostics
// Read-only. Never evaluate input or invoke a command.

static std::string number_or_false (const std::optional<std::pair<int, Ref>>& selection)
{
    return selection ? std::to_string (selection->first) : "#f";
}

void debug_navigation (App& app, const Stack& stack)
{
    const auto& frame = *stack.back ();
    std::vector<std::pair<std::string, int>> counts;
    for (const auto& item : *frame.index)
    {
        const auto kind = app.item_kind (*item);
        auto it = std::find_if (counts.begin (), counts.end (),
                                [&](const auto& c) { return c.first == kind; });
        if (it == counts.end ())
            counts.insert (counts.begin (), {kind, 1});   // newest kind first
        else
            ++it->second;
    }
    std::vector<std::string> shown;
    for (const auto& [kind, n] : counts)
        shown.push_back ("(" + kind + " . " + std::to_string (n) + ")");
    const bool history = stack.size () > 1;
    const Frame* parent = history ? stack[stack.size () - 2].get () : nullptr;
    say ("Focus");
    say ("  kind       " + app.kind (*frame.room));
    say ("  label      " + app.label (*frame.room));
    say ("Navigation");
    say ("  history    " + std::to_string (stack.size () - 1)
         + "  source " + (parent ? app.kind (*parent->room) : "#f")
         + "  selection " + number_or_false (parent ? parent->selection : std::nullopt)
         + "  rows " + std::to_string (frame.count ())
         + "  (" + join (shown, " ") + ")");
}

void debug_state (App& app, const Frame& frame)
{
    const int screens = !frame.pages ? 1 : frame.pages->start ? frame.pages->count
        : static_cast<int> (frame.pages->parts.size ());
    say ("  page       " + std::to_string (frame.page + 1) + "/" + std::to_string (screens)
         + "  cached-size "
         + (frame.size ? "(" + std::to_string (frame.size->first) + " . "
            + std::to_string (frame.size->second) + ")" : "#f"));
    say ("  listing    " + (frame.listing ? frame.listing->repr () : "#f")
         + "  window " + (frame.window ? app.describe_window (frame.window) : "#f"));
}

static void debug_row (App& app, const Item& r, size_t n)
{
    say ("[" + std::to_string (n) + "] " + app.kind (r) + "  " + app.label (r));
}

void debug_history (App& app, const Stack& stack)
{
    say ("History  " + std::to_string (stack.size () - 1) + " (newest first)");
    for (size_t n = 1; n < stack.size (); ++n)
    {
        const auto& frame = *stack[stack.size () - 1 - n];
        debug_row (app, *frame.room, n);
        say ("  selection  " + number_or_false (frame.selection)
             + "  rows " + std::to_string (frame.count ()));
        debug_state (app, frame);
    }
}

void debug_rows (App& app, const Refs& rows)
{
    say ("Rows  " + std::to_string (rows.size ()));
    for (size_t i = 0; i < rows.size (); ++i)
        debug_row (app, *rows[i], i + 1);
}

void debug_commands (const Commands& entries)
{
    say ("Command mappings");
    for (const auto& e : entries)
    {
        const auto& example = e.form->example;
        const auto plan = parse_command (entries,
                                         example.empty () ? e.name : e.name + " " + example);
        say (std::string{"  "} + (e.global ? "global" : "local") + "  " + e.name + " "
             + (example.empty () ? e.form->params : example) + " -> " + plan.repr);
    }
    say ("  [ -> (page -1)  ] -> (page 1)  N -> (row N)  ? -> (help)");
}
}
