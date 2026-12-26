// SPDX-License-Identifier: GPL-2.0-or-later
// Frames, paging, the terminal reader and the read-eval-display loop.
#include "shell-core.hpp"

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <set>

#ifndef _WIN32
#include <termios.h>
#include <unistd.h>
#endif
#ifdef GNC_SHELL_READLINE
#include <readline/history.h>
#include <readline/readline.h>
#endif

namespace gnc::shell
{
// ---------------------------------------------------------------- Frames

Ref Frame::row (int i) const
{
    const auto& item = (*index)[i];
    return build ? build (item) : item;
}

Refs Frame::slice (int start, int end) const
{
    Refs rows;
    for (int i = start; i < end; ++i)
        rows.push_back (row (i));
    return rows;
}

FramePtr make_frame (Ref room, Refs rows, Render render, Open open, PlanRef listing,
                     WindowRef window)
{
    auto frame = std::make_shared<Frame> ();
    frame->room = std::move (room);
    frame->index = std::make_shared<const Refs> (std::move (rows));
    frame->render = std::move (render);
    frame->open = std::move (open);
    frame->listing = std::move (listing);
    frame->window = std::move (window);
    return frame;
}

// Keep raw references for interactive selection. Scripts render all rows
// in one pass and reuse them when returning from a child.
FramePtr row_frame (Ref room, Refs items, Render intro, Body body, Open open, PlanRef plan,
                    WindowRef range, Open build)
{
    if (interactive_terminal () && !items.empty ())
    {
        auto frame = std::make_shared<Frame> (*make_frame (
            std::move (room), std::move (items), std::move (intro), std::move (open),
            std::move (plan), std::move (range)));
        frame->body = std::move (body);
        frame->build = std::move (build);
        return frame;
    }
    if (build)
        for (auto& item : items)
            item = build (item);
    auto render = [rows = items, intro, body]
    {
        intro ();
        body (rows, 1, true);
    };
    return make_frame (std::move (room), std::move (items), std::move (render),
                       std::move (open), std::move (plan), std::move (range));
}

FramePtr with_render (const FramePtr& frame, Render render)
{
    auto copy = std::make_shared<Frame> (*frame);
    copy->render = std::move (render);
    return copy;
}

void push_frame (Stack& stack, Ref room) { stack.push_back (make_frame (std::move (room))); }

void pop_frame (Stack& stack)
{
    stack.pop_back ();
    auto parent = std::make_shared<Frame> (*stack.back ());
    parent->selection.reset ();
    stack.back () = std::move (parent);
}

Stack open_index (const Stack& stack, int n, bool sibling)
{
    const auto& parent = *stack.back ();
    if (n < 1 || n > parent.count ())
        throw ShellError{sibling ? "No more rows in that direction." : "Choose a listed number."};
    const auto row = parent.row (n - 1);
    auto selected = std::make_shared<Frame> (parent);
    selected->selection = std::make_pair (n, row);
    Stack result{stack};
    result.back () = std::move (selected);
    push_frame (result, parent.open ? parent.open (row) : row);
    return result;
}

Stack move_sibling (const Stack& stack, int direction)
{
    Stack parents{stack.begin (), stack.end () - 1};
    return open_index (parents, parents.back ()->selection->first + direction, true);
}

// ---------------------------------------------------------------- App defaults

std::string App::key (const Item& room)
{
    return std::to_string (reinterpret_cast<std::uintptr_t> (&room));
}

void App::narrate (const Item& room, const std::string& mode, const Item*)
{
    if (mode != "brief")
        say (title (room));
}

FramePtr App::show (const Ref& room, Refs rows, const std::string& empty)
{
    auto body = [this, empty](const Refs& xs, int first, bool)
    {
        if (xs.empty ())
            say (empty);
        for (const auto& x : xs)
            say ("[" + std::to_string (first++) + "] " + label (*x));
    };
    return row_frame (room, std::move (rows), [] {}, body);
}

Choice App::find (const Ref&, const std::string&, const std::string&)
{
    throw ShellError{"Nothing to open."};
}

void App::execute (Shell&, const Plan&) { throw ShellError{"Unsupported command."}; }

// ---------------------------------------------------------------- Screen

std::string narrative_mode (const std::string& verbosity, bool visited, bool force)
{
    return force || verbosity == "verbose" || (verbosity == "brief" && !visited)
        ? "full" : "brief";
}

ScreenPolicy screen_policy (const std::string& reason, const std::string& mode,
                            bool terminal, bool moved)
{
    const bool fresh = reason == "dates" || reason == "page";
    const bool clear = terminal
        && (reason == "clear"
            || (mode != "off" && (moved || fresh))
            || (mode == "on" && (reason == "listing" || reason == "look")));
    return {clear,
            clear || fresh || (terminal && (moved || reason == "look")),
            clear || fresh || reason == "start" || reason == "look" || reason == "clear"};
}

// Keep the first visible character in view when reflowing a text screen.
static int reflow_part (const Pages& old, const std::vector<std::string>& parts)
{
    size_t left = 0;
    for (int i = 0; i < old.part; ++i)
        left += length (old.parts[i]);
    for (size_t i = 0;; ++i)
    {
        const auto n = length (parts[i]);
        if (left < n || i == parts.size () - 1)
            return static_cast<int> (i);
        left -= n;
    }
}

static int screen_count (const Pages& pages)
{
    return pages.start ? pages.count : static_cast<int> (pages.parts.size ());
}

static std::string page_label (int i, int count, int part, int parts)
{
    auto label = "Page " + std::to_string (i + 1) + "/" + std::to_string (count);
    if (parts > 1)
        label += " (" + std::to_string (part + 1) + "/" + std::to_string (parts) + ")";
    return label + "  [ prev  ] next";
}

// Text views have one group. A numbered listing has one group per slice.
// Both can span multiple screens when lines wrap or a footer overflows.
FramePtr present_screen (const FramePtr& frame, const std::string& reason, ScreenPolicy policy,
                         const std::string& text, const std::string& header,
                         const std::string& menu, const std::string& prompt,
                         std::optional<int> direction)
{
    const int width = terminal_width ();
    const int space = terminal_height () - display_lines (menu, width)
        - display_lines (prompt, width) - display_lines (header, width) - 1;
    const auto& body = frame->body;
    const Pages* old = (reason == "back" || reason == "page") && frame->pages
        ? &*frame->pages : nullptr;
    const auto intro = old && (body || direction) ? old->intro : text;
    const int total = body ? frame->count () : 1;
    auto capacity = [&](int n)
    {
        const int m = body ? total : n;
        return std::max (1, space - display_lines (page_label (m - 1, m, n - 1, body ? n : 1),
                                                   width));
    };
    // Allow one heading line. Only the first slice carries the introduction.
    const int stride = std::max (1, capacity (1) - 1);
    const int lines_before = body ? display_lines (intro, width) : 0;
    const int first = total <= space - lines_before - 1
        ? total : std::max (1, stride - lines_before);
    const int count = 1 + (std::max (0, total - first) + stride - 1) / stride;
    auto invalid = [] { return ShellError{"No page in that direction."}; };
    // A missing part selects the last one.
    auto render = [&](int i, std::optional<int> part)
    {
        if (i < 0 || i >= count)
            throw invalid ();
        const int start = i == 0 ? 0 : first + (i - 1) * stride;
        const int end = std::min (total, i == 0 ? first : start + stride);
        std::string output = intro;
        if (body)
        {
            Capture capture;
            if (i == 0)
                out () << intro;
            body (frame->slice (start, end), start + 1, end == total);
            output = capture.str ();
        }
        const int lines = display_lines (output, width);
        Pages pages;
        pages.intro = intro;
        if (body) pages.start = start;
        pages.count = count;
        pages.parts = lines <= (count == 1 ? space : capacity (1))
            ? std::vector<std::string>{output} : paginate (output, width, capacity (lines));
        const int last = static_cast<int> (pages.parts.size ()) - 1;
        pages.part = !part ? last
            : old && direction && !body ? reflow_part (*old, pages.parts)
            : std::min (*part, last);
        return pages;
    };
    const bool cached = old && frame->size
        && *frame->size == std::make_pair (terminal_width (), terminal_height ());
    const auto start = old ? old->start : std::nullopt;
    const int i = cached && body ? frame->page
        : !start || *start < first ? 0 : 1 + (*start - first) / stride;
    Pages current;
    if (cached)
        current = *old;
    else
    {
        if (direction && !old)
            throw invalid ();
        current = render (i, old ? old->part : 0);
    }
    const int part = current.part + direction.value_or (0);
    const bool within = part >= 0 && part < static_cast<int> (current.parts.size ());
    const int group = within ? i : i + *direction;
    Pages pages;
    if (within)
    {
        pages = current;
        pages.part = part;
    }
    else
        pages = render (group, *direction > 0 ? std::optional<int>{0} : std::nullopt);
    const int index = body ? group : pages.part;
    const int parts = body ? static_cast<int> (pages.parts.size ()) : 1;
    const bool paged = screen_count (pages) > 1 || parts > 1;
    // Validate the page before touching the terminal.
    if (policy.clear) out () << "\x1b[2J\x1b[H";
    if (paged || policy.header) out () << header;
    out () << pages.parts[pages.part];
    if (paged)
        say (style (Role::heading, page_label (index, screen_count (pages), pages.part, parts)));
    auto result = std::make_shared<Frame> (*frame);
    result->page = index;
    result->pages = paged ? std::optional<Pages>{std::move (pages)} : std::nullopt;
    result->size = std::make_pair (terminal_width (), terminal_height ());
    return result;
}

// ---------------------------------------------------------------- Terminal

namespace
{
#ifndef _WIN32
// Without Readline, let the terminal deliver Ctrl-L without waiting for Enter.
struct FormFeedEol
{
    termios saved{};
    bool active;
    FormFeedEol () : active{tcgetattr (STDIN_FILENO, &saved) == 0}
    {
        if (!active) return;
        auto mode = saved;
        mode.c_cc[VEOL] = '\f';
        tcsetattr (STDIN_FILENO, TCSANOW, &mode);
    }
    ~FormFeedEol () { if (active) tcsetattr (STDIN_FILENO, TCSANOW, &saved); }
};
#endif

#ifdef GNC_SHELL_READLINE
Completer completer;

char* next_match (const char* text, int state)
{
    static std::vector<std::string> pending;
    static size_t next;
    if (!state)
    {
        // rl_point is a byte offset. Use only the buffer up to it.
        pending = completer (std::string (rl_line_buffer, rl_point), text);
        next = 0;
    }
    return next < pending.size () ? strdup (pending[next++].c_str ()) : nullptr;
}

char** complete (const char* text, int, int)
{
    rl_attempted_completion_over = 1;   // never complete file names
    return rl_completion_matches (text, next_match);
}

int clear_screen (int count, int key)
{
    rl_replace_line ("clear", 0);
    return rl_newline (count, key);
}
#endif
}

Reader terminal_reader (Completer words)
{
#ifdef GNC_SHELL_READLINE
    // Never read or write a history file for financial commands.
    if (isatty (STDIN_FILENO) && isatty (STDERR_FILENO))
    {
        static char breaks[] = " \t\n\"'`;()";
        completer = std::move (words);
        rl_readline_name = "GnuCash";
        rl_instream = stdin;
        rl_outstream = stderr;
        rl_basic_word_break_characters = breaks;
        rl_attempted_completion_function = complete;
        if (interactive_terminal ())
            rl_bind_key ('\f', clear_screen);
        return [](const std::string& prompt) -> std::optional<std::string>
        {
            std::unique_ptr<char, decltype (&std::free)> line{
                readline (style (Role::prompt, prompt).c_str ()), &std::free};
            if (!line)
                return {};
            if (std::string_view{line.get ()}.find_first_not_of (" \t") != std::string_view::npos)
                add_history (line.get ());
            return std::string{line.get ()};
        };
    }
#else
    (void) words;
#endif
    return [](const std::string& prompt) -> std::optional<std::string>
    {
        std::cerr << style (Role::heading, prompt) << std::flush;
        std::string line;
        bool got = false;
        if (interactive_terminal ())
        {
#ifndef _WIN32
            FormFeedEol eol;
#endif
            for (int c; (c = std::cin.get ()) != EOF;)
            {
                got = true;
                if (c == '\f') return std::string{"clear"};
                if (c == '\n') break;
                line += static_cast<char> (c);
            }
        }
        else
            got = static_cast<bool> (std::getline (std::cin, line));
        if (got)
            return line;
        // Ctrl-D has no echoed Enter.
        if (isatty (2))
            std::cerr << std::endl;
        return {};
    };
}

// ---------------------------------------------------------------- Session

namespace
{
class Session final : public Shell
{
public:
    explicit Session (App& app)
        : m_app{app}, m_stack{make_frame (app.home ())}, m_options{default_settings ()} {}

    void run (Reader reader);

    Ref room () const override { return current ().room; }
    bool at_root () const override { return m_app.is_root (*room ()); }
    void to_root () override
    {
        if (!at_root ())
            push_frame (m_stack, m_app.home ());
    }
    void enter (Ref room) override
    {
        auto next = m_stack;
        push_frame (next, std::move (room));
        visit (std::move (next));
    }
    void show (Refs rows, const std::string& empty) override
    {
        display (m_app.show (room (), std::move (rows), empty));
    }
    void display (FramePtr frame) override
    {
        m_stack.back () = frame;
        frame->render ();
    }
    void load (const PlanRef& plan, const std::any& request) override
    {
        const auto frame = m_stack.back ();
        display (m_app.load (frame, plan, request));
    }
    void redraw (const std::string& reason, const std::function<void ()>& thunk) override
    {
        if (!interactive_terminal ())
        {
            thunk ();
            return;
        }
        std::string text;
        {
            Capture capture;
            thunk ();
            text = capture.str ();
        }
        present (reason, text, {});
    }

private:
    const Frame& current () const { return *m_stack.back (); }
    const Frame* parent () const
    {
        return m_stack.size () > 1 ? m_stack[m_stack.size () - 2].get () : nullptr;
    }
    std::string title () const { return m_app.title (*current ().room); }
    std::string path ();
    void describe (bool force = false);
    void visit (Stack next)
    {
        m_stack = std::move (next);
        describe ();
    }
    void back ();
    void choose (const Choice& choice);
    const std::vector<Link>& links ();
    Commands available ();
    Commands prompt_commands () { return m_last_menu ? m_last_menu->second : available (); }
    void command (const Plan& plan, const Commands& entries);
    void present (const std::string& reason, const std::string& text,
                  std::optional<int> direction);

    App& m_app;
    Stack m_stack;
    /* Settings belong to the session and survive back and sibling navigation. */
    Options m_options;
    std::set<std::string> m_visited;
    /* Only a successful redraw changes the commands at an interactive prompt.
     * Scripts have no menu, so resolve their commands against the current frame. */
    std::optional<std::pair<std::string, Commands>> m_last_menu;
    std::string m_last_menu_signature;
    Ref m_links_room;
    std::vector<Link> m_links;
    Stack m_saved;
};

std::string Session::path ()
{
    const auto listing = current ().listing;
    std::vector<std::string> parts{
        style (Role::heading, m_app.crumb (*current ().room, listing))};
    int rest = static_cast<int> (m_stack.size ()) - 2;
    for (int depth = 0;; ++depth)
    {
        if (rest < 0 || depth == 3 || m_app.is_root (*m_stack[rest]->room)
            || (depth == 0 && m_app.is_hierarchy (*current ().room)))
            break;
        const auto& r = *m_stack[rest]->room;
        parts.insert (parts.begin (), style (Role::ancestor,
                                             fit_text (m_app.crumb (r, listing), 34)));
        rest = m_app.is_hierarchy (r) ? -1 : rest - 1;
    }
    return join (parts, " > ");
}

void Session::describe (bool force)
{
    const auto room = current ().room;
    const auto key = m_app.key (*room);
    const auto mode = narrative_mode (m_options.at ("verbosity"), m_visited.count (key), force);
    m_app.narrate (*room, mode, parent () ? parent ()->room.get () : nullptr);
    if (mode == "full")
        m_visited.insert (key);
    const auto contents = m_app.contents (room, parent ());
    if (auto frame = std::get_if<FramePtr> (&contents))
    {
        display (*frame);
        m_stack.back () = with_render (m_stack.back (), [this] { describe (); });
    }
    else
        load (std::get<PlanRef> (contents), {});
}

void Session::back ()
{
    pop_frame (m_stack);
    const auto saved = m_stack.back ();
    const bool cached = saved->pages && saved->size
        && *saved->size == std::make_pair (terminal_width (), terminal_height ());
    if (cached || (saved->body && saved->pages))
        return;
    if (saved->render)
        saved->render ();
    else
        describe ();
    // Re-describing an immediate view must preserve its page on resize.
    m_stack.back () = saved;
}

void Session::choose (const Choice& choice)
{
    if (choice.rooms.empty ())
        throw ShellError{"No matching " + choice.noun + "."};
    if (choice.rooms.size () == 1)
    {
        enter (choice.rooms.front ());
        return;
    }
    if (!choice.question.empty ())
        say (choice.question);
    else
    {
        to_root ();
        say ("Ambiguous " + choice.noun + ". Enter a row number.");
    }
    show (choice.rooms, "");
}

// A read-only view's links are stable across prompts, help and completion.
const std::vector<Link>& Session::links ()
{
    if (m_links_room != room ())
    {
        m_links = m_app.links (*room ());
        m_links_room = room ();
    }
    return m_links;
}

Commands Session::available ()
{
    const auto& frame = current ();
    const std::string period = !frame.listing ? "" : frame.window ? "bounded" : "all";
    return m_app.commands (room (), links (), parent (),
                           parent () && parent ()->selection, period);
}

void Session::command (const Plan& plan, const Commands& entries)
{
    switch (plan.op)
    {
    case Op::empty:
    case Op::quit:
        return;
    case Op::page:
        if (!interactive_terminal ())
            throw ShellError{"No page in that direction."};
        present ("page", "", plan.n);
        return;
    case Op::debug:
        if (plan.arg == "history")
            debug_history (m_app, m_stack);
        else if (plan.arg == "rows")
            debug_rows (m_app, current ().slice (0, current ().count ()));
        else if (plan.arg == "commands")
            debug_commands (entries);
        else
        {
            debug_navigation (m_app, m_stack);
            debug_state (m_app, current ());
            say ("Terminal");
            say ("  dimensions " + std::to_string (terminal_width ()) + "x"
                 + std::to_string (terminal_height ()) + "  interactive? "
                 + (interactive_terminal () ? "#t" : "#f"));
            say ("  verbosity  " + m_options.at ("verbosity") + "  screen "
                 + m_options.at ("screen") + "  colour " + m_options.at ("colour"));
        }
        return;
    case Op::help:
        if (plan.value == "topic")
            m_app.topic_help (plan.arg);
        else
            show_help (m_app, current (), title (), entries, plan.arg);
        return;
    case Op::show_settings:
        show_settings (m_options, plan.arg);
        return;
    case Op::set:
    {
        m_options[plan.arg] = plan.value;
        if (plan.arg == "colour")
            set_colour (plan.value);
        auto heading = plan.arg;
        heading[0] = static_cast<char> (std::toupper (heading[0]));
        say ((plan.arg == "verbosity" ? "Descriptions" : heading) + ": " + plan.value);
        return;
    }
    case Op::period:
        redraw ("dates", [&] { load (current ().listing, plan.data); });
        return;
    case Op::step:
    case Op::skip:
        redraw ("dates", [&] { load (current ().listing, plan.data); });
        return;
    case Op::where:
        m_app.narrate (*room (), "where", parent () ? parent ()->room.get () : nullptr);
        return;
    case Op::follow:
        redraw ("visit", [&]
        {
            const auto& all = links ();
            const auto it = std::find_if (all.begin (), all.end (),
                                          [&](const Link& l) { return l.name == plan.arg; });
            if (it == all.end ())
                throw ShellError{"Nothing to open."};
            const auto target = it->target ();
            if (auto choice = std::get_if<Choice> (&target))
                choose (*choice);
            else
                enter (std::get<Ref> (target));
        });
        return;
    case Op::enter:
        redraw ("visit", [&] { choose (m_app.find (room (), plan.arg, plan.value)); });
        return;
    case Op::sibling:
        redraw ("visit", [&] { visit (move_sibling (m_stack, plan.n)); });
        return;
    case Op::row:
        redraw ("visit", [&] { visit (open_index (m_stack, plan.n)); });
        return;
    case Op::home:
        redraw ("visit", [&] { enter (m_app.home ()); });
        return;
    case Op::up:
        redraw ("visit", [&] { enter (m_app.up (room (), parent ())); });
        return;
    case Op::back:
        redraw ("back", [&] { back (); });
        return;
    case Op::clear:
    case Op::look:
        redraw (plan.op == Op::clear ? "clear" : "look", [&]
        {
            if (current ().listing)
            {
                if (!at_root ())
                    m_app.narrate (*room (), "full",
                                   parent () ? parent ()->room.get () : nullptr);
                current ().render ();
            }
            else
                describe (true);
        });
        return;
    case Op::app:
        m_app.execute (*this, plan);
        return;
    }
}

void Session::present (const std::string& reason, const std::string& text,
                       std::optional<int> direction)
{
    const bool moved = m_app.key (*m_saved.back ()->room) != m_app.key (*room ());
    const auto policy = screen_policy (reason, m_options.at ("screen"), screen_capable (), moved);
    const auto entries = available ();
    // Identifies the menu: the room kind and everything it offers.
    auto signature = m_app.kind (*room ());
    for (const auto& e : entries)
        signature += "\n" + e.name + "\t" + e.usage () + "\t" + e.label + "\t" + e.target.repr;
    const auto menu_output = menu_text (m_app, current (), title (), entries);
    std::string header;
    {
        Capture capture;
        say (path ());
        header = capture.str ();
    }
    m_stack.back () = present_screen (m_stack.back (), reason, policy, text, header,
                                      menu_output, command_prompt (title ()), direction);
    if (policy.menus || !m_last_menu || signature != m_last_menu_signature)
    {
        out () << menu_output;
        m_last_menu = std::make_pair (std::string{}, entries);
        m_last_menu_signature = signature;
    }
}

void Session::run (Reader reader)
{
    auto read_command = reader ? std::move (reader) : terminal_reader (
        [this](const std::string& line, const std::string& text)
        {
            return completions (prompt_commands (), line, text,
                                [this](const std::string& k) { return m_app.names (room (), k); });
        });
    if (interactive_terminal ())
    {
        m_saved = m_stack;
        std::string text;
        {
            Capture capture;
            describe ();
            text = capture.str ();
        }
        present ("start", text, {});
    }
    while (true)
    {
        out ().flush ();
        const auto line = read_command (command_prompt (title ()));
        if (!line)
            break;
        // A failed command restores the selection and any cached pages.
        m_saved = m_stack;
        try
        {
            const auto entries = prompt_commands ();
            const auto plan = parse_command (entries, *line);
            if (plan.op == Op::quit)
                break;
            command (plan, entries);
        }
        catch (const ShellError& error)
        {
            m_stack = m_saved;
            say (style (Role::error, error.what ()));
        }
    }
    out ().flush ();
}
}

void run_shell (App& app, Reader reader) { Session{app}.run (std::move (reader)); }
}
