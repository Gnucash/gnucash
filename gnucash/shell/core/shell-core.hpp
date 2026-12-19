// SPDX-License-Identifier: GPL-2.0-or-later
// The generic read-only shell. It must not depend on any GnuCash module.
#pragma once

#include <any>
#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <ostream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

namespace gnc::shell
{
// ---------------------------------------------------------------- Output

/** A recoverable command error. The session restores its history. */
struct ShellError : std::runtime_error
{
    using std::runtime_error::runtime_error;
};

std::ostream& out ();
void say (std::string_view line = {});

/** Redirect out() into a string for the lifetime of the object. */
class Capture
{
public:
    Capture ();
    ~Capture ();
    Capture (const Capture&) = delete;
    Capture& operator= (const Capture&) = delete;
    std::string str () const;
private:
    struct Impl;
    std::unique_ptr<Impl> m_impl;
};

/** Keep control characters in external data away from the terminal. */
std::string clean (const char* text);

// ---------------------------------------------------------------- Text

/** Unicode operations supplied by the application; ASCII by default. */
struct CharOps
{
    int (*width) (char32_t) = nullptr;
    char32_t (*fold) (char32_t) = nullptr;
};
void set_char_ops (CharOps ops);

std::u32string decode (std::string_view utf8);
std::string encode (std::u32string_view text);
size_t length (std::string_view utf8);
std::string fold (std::string_view utf8);
bool equal_ci (std::string_view a, std::string_view b);
bool prefix_ci (std::string_view prefix, std::string_view text);
bool contains_ci (std::string_view text, std::string_view needle);
std::string join (const std::vector<std::string>& words, std::string_view separator);
std::vector<std::string> tokenize (std::string_view line);
bool all_digits (std::string_view s);

/** Fix the reported size, for tests. */
void override_terminal_size (std::optional<std::pair<int, int>> size);
int terminal_width ();
int terminal_height ();
std::optional<std::pair<int, int>> terminal_size ();
int text_width (std::string_view text);
int display_lines (std::string_view text, int columns);
std::vector<std::string> paginate (std::string_view text, int columns, int capacity);
std::string fit_text (std::string_view text, int limit);

// ---------------------------------------------------------------- Style

enum class Role { shortcut, entity, heading, prompt, ancestor, separator, warning, error };

std::string style (Role role, std::string_view text);
bool interactive_terminal ();
bool screen_capable ();
void set_colour (std::string_view mode);

/** Decide once per session. Keep transcripts and redirected prompts plain. */
class TerminalStyle
{
public:
    TerminalStyle ();
    ~TerminalStyle ();
};

// ---------------------------------------------------------------- Grid

/** Anything that can be listed: a room, a row or a not yet built row. */
struct Item
{
    virtual ~Item () = default;
};
using Ref = std::shared_ptr<const Item>;
using Refs = std::vector<Ref>;

enum class ColumnRole { fixed, text, entity, number, index };

struct Column
{
    std::string title;
    ColumnRole role;
    std::function<std::string (const Item&)> text;
    bool optional = false;
};

using Line = std::vector<std::string>;

/** Returns the widths, or nothing when the rows had to be stacked. */
std::optional<std::vector<int>> render_grid (const std::vector<Column>& specs,
                                             const std::vector<Line>& lines,
                                             std::optional<int> available);
struct Grid
{
    std::vector<Column> specs;
    std::optional<std::vector<int>> widths;
};
Grid render_rows (const std::vector<Column>& columns, const Refs& items,
                  const std::function<std::string (const Item&, int)>& index,
                  int first, std::optional<int> available);
void render_footer (std::optional<int> edge, std::string_view label,
                    const std::vector<std::string>& values);

// ---------------------------------------------------------------- Frames

/** An application's listing plan and date window, opaque to the shell. */
struct Plan_data
{
    virtual ~Plan_data () = default;
    virtual std::string repr () const = 0;
};
using PlanRef = std::shared_ptr<const Plan_data>;
using WindowRef = std::shared_ptr<const void>;

using Render = std::function<void ()>;
/** Render the rows numbered from first; last is true for the final slice. */
using Body = std::function<void (const Refs&, int first, bool last)>;
using Open = std::function<Ref (const Ref&)>;

struct Pages
{
    std::string intro;
    std::optional<int> start;
    int count = 1;
    std::vector<std::string> parts;
    int part = 0;
};

struct Frame
{
    Ref room;
    std::shared_ptr<const Refs> index = std::make_shared<Refs> ();
    Open build;                 // empty: rows are already built
    Open open;                  // empty: a row is its own destination
    Render render;
    Body body;
    PlanRef listing;
    WindowRef window;
    std::optional<std::pair<int, Ref>> selection;
    int page = 0;
    std::optional<Pages> pages;
    std::optional<std::pair<int, int>> size;

    int count () const { return static_cast<int> (index->size ()); }
    Ref row (int i) const;
    Refs slice (int start, int end) const;
};
using FramePtr = std::shared_ptr<const Frame>;
/** The back of the vector is the current frame. Copy it to roll back. */
using Stack = std::vector<FramePtr>;

FramePtr make_frame (Ref room, Refs rows = {}, Render render = {}, Open open = {},
                     PlanRef listing = {}, WindowRef window = {});
FramePtr row_frame (Ref room, Refs items, Render intro, Body body, Open open = {},
                    PlanRef plan = {}, WindowRef range = {}, Open build = {});
FramePtr with_render (const FramePtr& frame, Render render);
void push_frame (Stack& stack, Ref room);
void pop_frame (Stack& stack);
Stack open_index (const Stack& stack, int n, bool sibling = false);
Stack move_sibling (const Stack& stack, int direction);

// ---------------------------------------------------------------- Commands

struct Choice
{
    std::string noun;
    Refs rooms;
    std::string question;
};

struct Link
{
    std::string name;
    std::string label;
    std::function<std::variant<Ref, Choice> ()> target;
};

enum class Op
{
    empty, quit, app, page, row, debug, help, show_settings, set, period, step, skip,
    where, follow, enter, sibling, home, up, back, clear, look
};

struct Plan
{
    Op op;
    std::string repr;           // shown by "debug commands"
    std::string arg;            // topic, setting, link or name
    std::string value;          // setting value
    int n = 0;                  // row or direction
    std::any data;              // application payload
};

struct Command;
using Commands = std::vector<Command>;
using Matches = std::function<std::vector<std::string> (const std::string&,
                                                       const std::vector<std::string>&)>;
using Directory = std::function<std::vector<std::string> (const std::string&)>;

/** A form determines a command's argument grammar. */
struct Form
{
    std::string params;
    std::string example;
    std::function<Plan (const Commands&, const Command&, const std::vector<std::string>&)> parse;
    std::function<std::vector<std::string> (const Commands&, const Command&,
                                            const std::vector<std::string>&,
                                            const Matches&, const Directory&)> complete;
    std::function<void (const Command&, const Frame&)> help;
};
using FormRef = std::shared_ptr<const Form>;

struct Command
{
    std::string name;
    std::string label;
    bool global;
    FormRef form;
    Plan target;                // fixed plan for simple forms
    std::string subject;        // e.g. a directory kind
    std::any data;              // application payload

    std::string usage () const;
};

class Menu
{
public:
    void global () { m_global = true; }
    void local () { m_global = false; }
    void add (std::string name, std::string label, FormRef form,
              std::string subject = {}, std::any data = {});
    void simple (std::string name, std::string label, Plan plan);
    Commands entries () const { return m_entries; }
private:
    bool m_global = true;
    Commands m_entries;
};

const Command* find_command (const Commands& entries, std::string_view name);
std::string unique (const std::string& key, const std::vector<std::string>& words);
std::optional<int> index_number (std::string_view s);
FormRef simple_form ();
FormRef named_form (std::string params, std::function<Plan (const Command&)> bare,
                    std::function<void (const Command&, const Frame&)> help);
FormRef help_form (std::vector<std::string> topics, std::string example);
void history_commands (Menu& menu, bool sibling, bool history);
void shell_commands (Menu& menu, FormRef help, const std::string& topic = {});
Plan parse_command (const Commands& entries, const std::string& line);
/** line ends at the cursor; text is the suffix readline will replace. */
std::vector<std::string> completions (const Commands& entries, const std::string& line,
                                      const std::string& text, const Directory& names = {});

struct Setting
{
    std::string name;
    std::string fallback;
    std::vector<std::string> values;
    std::string help;
};
const std::vector<Setting>& settings ();
using Options = std::map<std::string, std::string>;
Options default_settings ();

// ---------------------------------------------------------------- Application

/** The operations an application's commands may perform. */
class Shell
{
public:
    virtual ~Shell () = default;
    virtual Ref room () const = 0;
    virtual bool at_root () const = 0;
    virtual void to_root () = 0;
    virtual void enter (Ref room) = 0;
    virtual void show (Refs rows, const std::string& empty) = 0;
    virtual void display (FramePtr frame) = 0;
    virtual void load (const PlanRef& plan, const std::any& request) = 0;
    virtual void redraw (const std::string& reason, const std::function<void ()>& thunk) = 0;
};

using Contents = std::variant<FramePtr, PlanRef>;

/** Everything the shell needs to know about an application. */
class App
{
public:
    virtual ~App () = default;

    // Required.
    virtual Ref home () = 0;
    virtual std::string title (const Item& room) = 0;
    virtual Commands commands (const Ref& room, const std::vector<Link>& links, bool history,
                               bool sibling, const std::string& period_mode) = 0;

    virtual std::string kind (const Item&) { return "room"; }
    /** Identity of a room. The default is the object itself. */
    virtual std::string key (const Item& room);
    virtual std::string label (const Item& room) { return title (room); }
    virtual std::string crumb (const Item& room, const PlanRef&) { return title (room); }
    virtual bool is_root (const Item& room) { return key (room) == key (*home ()); }
    virtual bool is_hierarchy (const Item&) { return false; }
    virtual void narrate (const Item& room, const std::string& mode, const Item* source);
    virtual Contents contents (const Ref& room, const Frame*) { return show (room, {}, ""); }
    virtual FramePtr load (const FramePtr& frame, const PlanRef&, const std::any&) { return frame; }
    virtual Ref up (const Ref&, const Frame*) { return home (); }
    virtual std::vector<Link> links (const Item&) { return {}; }
    virtual Choice find (const Ref&, const std::string&, const std::string&);
    virtual std::vector<std::string> names (const Ref&, const std::string&) { return {}; }
    virtual FramePtr show (const Ref& room, Refs rows, const std::string& empty);
    virtual void execute (Shell&, const Plan&);
    virtual void command_help (const Command&, const Frame&) {}
    virtual void topic_help (const std::string&) {}
    virtual std::string menu_name (const Item&, const std::string& title) { return title; }
    virtual std::string row_hint (const Frame&) { return "Open a row"; }
    virtual void menu_footer (const Commands&) {}
    virtual std::string item_kind (const Item&) { return "item"; }
    virtual std::string describe_window (const WindowRef&) { return "-"; }
};

// ---------------------------------------------------------------- Screen, help, debug

std::string narrative_mode (const std::string& verbosity, bool visited, bool force);
struct ScreenPolicy
{
    bool clear = false, header = false, menus = false;
};
ScreenPolicy screen_policy (const std::string& reason, const std::string& mode,
                            bool terminal, bool moved);
FramePtr present_screen (const FramePtr& frame, const std::string& reason, ScreenPolicy policy,
                         const std::string& text, const std::string& header,
                         const std::string& menu, const std::string& prompt,
                         std::optional<int> direction);

std::string command_prompt (const std::string& title);
void show_settings (const Options& options, const std::string& key = {});
void show_help (App& app, const Frame& frame, const std::string& title,
                const Commands& entries, const std::string& topic);
std::string menu_text (App& app, const Frame& frame, const std::string& title,
                       const Commands& entries);
void debug_navigation (App& app, const Stack& stack);
void debug_state (App& app, const Frame& frame);
void debug_history (App& app, const Stack& stack);
void debug_rows (App& app, const Refs& rows);
void debug_commands (const Commands& entries);

// ---------------------------------------------------------------- Session

/** Returns a line, or nothing at end of input. */
using Reader = std::function<std::optional<std::string> (const std::string& prompt)>;
using Completer = std::function<std::vector<std::string> (const std::string& line,
                                                          const std::string& text)>;
Reader terminal_reader (Completer words);

/** Commands come from reader, or from the terminal when it is empty. */
void run_shell (App& app, Reader reader = {});
}
