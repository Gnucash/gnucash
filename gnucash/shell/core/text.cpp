// SPDX-License-Identifier: GPL-2.0-or-later
// Output, terminal styling, cell widths, pagination and aligned tables.
#include "shell-core.hpp"

#include <algorithm>
#include <cstdlib>
#include <iostream>
#include <numeric>
#include <sstream>

#ifdef _WIN32
#include <io.h>
#include <windows.h>
#define isatty _isatty
#else
#include <sys/ioctl.h>
#include <unistd.h>
#endif

namespace gnc::shell
{
// ---------------------------------------------------------------- Output

static std::ostream* current_out = &std::cout;

std::ostream& out () { return *current_out; }
void say (std::string_view line) { out () << line << '\n'; }

struct Capture::Impl
{
    std::ostringstream stream;
    std::ostream* previous;
};

Capture::Capture () : m_impl{std::make_unique<Impl> ()}
{
    m_impl->previous = current_out;
    current_out = &m_impl->stream;
}
Capture::~Capture () { current_out = m_impl->previous; }
std::string Capture::str () const { return m_impl->stream.str (); }

std::string clean (const char* text)
{
    auto chars = decode (text ? text : "");
    for (auto& c : chars)
        if (c < 0x20 || (c >= 0x7f && c <= 0x9f))
            c = ' ';
    return encode (chars);
}

// ---------------------------------------------------------------- Text

static CharOps char_ops;
void set_char_ops (CharOps ops) { char_ops = ops; }

std::u32string decode (std::string_view s)
{
    std::u32string result;
    result.reserve (s.size ());
    for (size_t i = 0; i < s.size ();)
    {
        const auto lead = static_cast<unsigned char> (s[i]);
        const size_t n = lead < 0x80 ? 1 : (lead >> 5) == 6 ? 2
                         : (lead >> 4) == 14 ? 3 : (lead >> 3) == 30 ? 4 : 1;
        char32_t c = n == 1 ? lead : lead & (0x7f >> n);
        size_t j = 1;
        for (; j < n && i + j < s.size (); ++j)
            c = (c << 6) | (static_cast<unsigned char> (s[i + j]) & 0x3f);
        result.push_back (c);
        i += j;
    }
    return result;
}

std::string encode (std::u32string_view text)
{
    std::string s;
    for (char32_t c : text)
    {
        if (c < 0x80)
            s += static_cast<char> (c);
        else
        {
            const int n = c < 0x800 ? 2 : c < 0x10000 ? 3 : 4;
            s += static_cast<char> ((0xf00 >> n & 0xff) | (c >> (6 * (n - 1))));
            for (int i = n - 2; i >= 0; --i)
                s += static_cast<char> (0x80 | ((c >> (6 * i)) & 0x3f));
        }
    }
    return s;
}

size_t length (std::string_view s) { return decode (s).size (); }

static char32_t fold_char (char32_t c)
{
    if (char_ops.fold)
        return char_ops.fold (c);
    return c >= 'A' && c <= 'Z' ? c + ('a' - 'A') : c;
}

std::string fold (std::string_view s)
{
    auto chars = decode (s);
    std::transform (chars.begin (), chars.end (), chars.begin (), fold_char);
    return encode (chars);
}

bool equal_ci (std::string_view a, std::string_view b) { return fold (a) == fold (b); }
bool prefix_ci (std::string_view prefix, std::string_view text)
{
    return fold (text).rfind (fold (prefix), 0) == 0;
}
bool contains_ci (std::string_view text, std::string_view needle)
{
    return fold (text).find (fold (needle)) != std::string::npos;
}

std::string join (const std::vector<std::string>& words, std::string_view separator)
{
    std::string result;
    for (size_t i = 0; i < words.size (); ++i)
    {
        if (i) result += separator;
        result += words[i];
    }
    return result;
}

std::vector<std::string> tokenize (std::string_view line)
{
    std::vector<std::string> words;
    std::string word;
    for (char c : line)
    {
        const auto u = static_cast<unsigned char> (c);
        if (u <= 0x20 || u == 0x7f)
        {
            if (!word.empty ()) words.push_back (std::move (word));
            word.clear ();
        }
        else
            word += c;
    }
    if (!word.empty ()) words.push_back (std::move (word));
    return words;
}

bool all_digits (std::string_view s)
{
    return std::all_of (s.begin (), s.end (), [](char c) { return c >= '0' && c <= '9'; });
}

// Query the terminal on each listing, including after a resize.
static std::optional<std::pair<int, int>> fixed_size;
void override_terminal_size (std::optional<std::pair<int, int>> size) { fixed_size = size; }

std::optional<std::pair<int, int>> terminal_size ()
{
    if (fixed_size)
        return fixed_size;
#ifdef _WIN32
    CONSOLE_SCREEN_BUFFER_INFO info{};
    if (GetConsoleScreenBufferInfo (GetStdHandle (STD_OUTPUT_HANDLE), &info))
        return std::make_pair (info.srWindow.Right - info.srWindow.Left + 1,
                               info.srWindow.Bottom - info.srWindow.Top + 1);
#elif defined(TIOCGWINSZ)
    struct winsize size{};
    if (ioctl (STDOUT_FILENO, TIOCGWINSZ, &size) == 0)
        return std::make_pair (int (size.ws_col), int (size.ws_row));
#endif
    return {};
}

static int dimension_or (int reported, const char* variable, int fallback)
{
    if (reported > 0)
        return reported;
    if (const char* value = std::getenv (variable))
    {
        char* end;
        const long n = std::strtol (value, &end, 10);
        if (end != value && !*end && n > 0 && n <= 100000)
            return static_cast<int> (n);
    }
    return fallback;
}

int terminal_width ()
{
    const auto size = terminal_size ();
    return dimension_or (size ? size->first : 0, "COLUMNS", 80);
}

int terminal_height ()
{
    const auto size = terminal_size ();
    return dimension_or (size ? size->second : 0, "LINES", 24);
}

static int cells (char32_t c)
{
    return c < 128 || !char_ops.width ? 1 : char_ops.width (c);
}

int text_width (std::string_view text)
{
    int n = 0;
    for (auto c : decode (text))
        n += cells (c);
    return n;
}

static int ceiling (int n, int d) { return (n + d - 1) / d; }

// Count terminal cells, ignoring SGR colour sequences.
int display_lines (std::string_view text, int columns)
{
    const auto chars = decode (text);
    int n = 0, lines = 0;
    for (size_t i = 0; i < chars.size (); ++i)
    {
        if (chars[i] == '\n')
        {
            lines += std::max (1, ceiling (n, columns));
            n = 0;
        }
        else if (chars[i] == 0x1b)
        {
            const auto end = chars.find (U'm', i);
            if (end != std::u32string::npos)
                i = end;
        }
        else
            n += cells (chars[i]);
    }
    return lines + ceiling (n, columns);
}

// Keep complete lines, including ANSI attributes, together on each page.
std::vector<std::string> paginate (std::string_view text, int columns, int capacity)
{
    std::vector<std::string> chunks;
    size_t start = 0, i = 0;
    int used = 0;
    while (i < text.size ())
    {
        const auto newline = text.find ('\n', i);
        const size_t end = newline == std::string_view::npos ? text.size () : newline + 1;
        const int cost = display_lines (text.substr (i, end - i), columns);
        if (used > 0 && used + cost > capacity)
        {
            chunks.emplace_back (text.substr (start, i - start));
            start = i;
            used = 0;
        }
        used += cost;
        i = end;
    }
    chunks.emplace_back (text.substr (start));
    return chunks;
}

std::string fit_text (std::string_view text, int limit)
{
    if (text_width (text) <= limit)
        return std::string{text};
    const auto chars = decode (text);
    int left = limit - 1;
    size_t i = 0;
    for (; i < chars.size (); ++i)
    {
        left -= cells (chars[i]);
        if (left < 0) break;
    }
    return encode (std::u32string_view{chars}.substr (0, i)) + "\u2026";
}

// ---------------------------------------------------------------- Style

static bool colour_enabled = false;
static bool interactive = false;

bool interactive_terminal () { return interactive; }

bool screen_capable ()
{
    if (!interactive)
        return false;
    const char* term = std::getenv ("TERM");
    return term && *term && !equal_ci (term, "dumb");
}

TerminalStyle::TerminalStyle ()
{
    interactive = isatty (0) && isatty (1) && isatty (2);
    colour_enabled = screen_capable () && !std::getenv ("NO_COLOR");
}

TerminalStyle::~TerminalStyle () { interactive = colour_enabled = false; }

void set_colour (std::string_view mode)
{
    colour_enabled = screen_capable ()
        && (mode == "on" || (mode == "auto" && !std::getenv ("NO_COLOR")));
}

std::string style (Role role, std::string_view text)
{
    if (!colour_enabled)
        return std::string{text};
    const char* code = "1";
    switch (role)
    {
    case Role::shortcut: code = "1;36"; break;
    case Role::entity: code = "36"; break;
    case Role::heading:
    case Role::prompt: code = "1"; break;
    case Role::ancestor:
    case Role::separator: code = "2"; break;
    case Role::warning: code = "33"; break;
    case Role::error: code = "31"; break;
    }
    // Readline counts prompt columns unless escapes are marked invisible.
    auto escape = [role](const char* n)
    {
        auto s = std::string{"\x1b["} + n + "m";
        return role == Role::prompt ? "\x01" + s + "\x02" : s;
    };
    return escape (code) + std::string{text} + escape ("0");
}

// ---------------------------------------------------------------- Grid

static std::optional<std::vector<int>>
column_widths (const std::vector<Column>& specs, const std::vector<Line>& lines,
               std::optional<int> available)
{
    std::vector<int> widths;
    for (const auto& spec : specs)
        widths.push_back (text_width (spec.title));
    for (const auto& line : lines)
        for (size_t i = 0; i < widths.size (); ++i)
            widths[i] = std::max (widths[i], text_width (line[i]));
    if (!available)
        return widths;
    int excess = std::accumulate (widths.begin (), widths.end (), 0)
        + 2 * (static_cast<int> (specs.size ()) - 1) - *available;
    for (auto role : {ColumnRole::text, ColumnRole::entity})
        for (size_t i = 0; i < specs.size (); ++i)
            if (excess > 0 && specs[i].role == role)
            {
                const int cut = std::min (excess, std::max (0, widths[i] - 6));
                excess -= cut;
                widths[i] -= cut;
            }
    if (excess > 0)
        return {};
    return widths;
}

static std::string cell (const std::string& text, const Column& spec, int size, bool heading)
{
    const auto shown = fit_text (text, size);
    const std::string pad (std::max (0, size - text_width (shown)), ' ');
    const auto value = heading ? shown
        : spec.role == ColumnRole::entity ? style (Role::entity, shown)
        : spec.role == ColumnRole::index ? style (Role::shortcut, shown) : shown;
    return spec.role == ColumnRole::number ? pad + value : value + pad;
}

std::optional<std::vector<int>>
render_grid (const std::vector<Column>& specs, const std::vector<Line>& lines,
             std::optional<int> available)
{
    const auto sizes = column_widths (specs, lines, available);
    if (sizes)
    {
        auto line = [&](const Line& values, bool header)
        {
            Line shown;
            for (size_t i = 0; i < specs.size (); ++i)
                shown.push_back (cell (values[i], specs[i], (*sizes)[i], header));
            auto s = join (shown, "  ");
            s.erase (s.find_last_not_of (' ') + 1);
            return s;
        };
        Line titles;
        for (const auto& spec : specs)
            titles.push_back (spec.title);
        say (style (Role::heading, line (titles, true)));
        for (const auto& values : lines)
            say (line (values, false));
        return sizes;
    }
    // At narrow widths keep each monetary amount intact.
    for (const auto& values : lines)
    {
        say (style (Role::shortcut, values[0]));
        for (size_t i = 1; i < specs.size (); ++i)
        {
            const auto& value = values[i];
            if (value.empty ())
                continue;
            const auto prefix = "  " + specs[i].title + "  ";
            const int room = std::max (1, *available - text_width (prefix));
            const bool fits = specs[i].role == ColumnRole::text
                || specs[i].role == ColumnRole::entity;
            const auto shown = fits ? fit_text (value, room) : value;
            say (prefix + (specs[i].role == ColumnRole::entity
                           ? style (Role::entity, shown) : shown));
        }
    }
    return {};
}

Grid render_rows (const std::vector<Column>& columns, const Refs& items,
                  const std::function<std::string (const Item&, int)>& index,
                  int first, std::optional<int> available)
{
    std::vector<Column> specs{{"", ColumnRole::index, {}}};
    std::vector<Line> lines;
    for (size_t i = 0; i < items.size (); ++i)
        lines.push_back ({index (*items[i], first + static_cast<int> (i))});
    // Evaluate each cell once. Omit an optional column only when empty throughout.
    for (const auto& column : columns)
    {
        Line values;
        for (const auto& item : items)
            values.push_back (column.text (*item));
        if (column.optional && std::all_of (values.begin (), values.end (),
                                            [](const auto& v) { return v.empty (); }))
            continue;
        specs.push_back (column);
        for (size_t i = 0; i < items.size (); ++i)
            lines[i].push_back (std::move (values[i]));
    }
    auto widths = render_grid (specs, lines, available);
    return {std::move (specs), std::move (widths)};
}

void render_footer (std::optional<int> edge, std::string_view label,
                    const std::vector<std::string>& values)
{
    for (const auto& value : values)
    {
        const int gap = edge ? std::max (2, *edge - text_width (label) - text_width (value)) : 2;
        say (style (Role::heading, std::string{label} + std::string (gap, ' ') + value));
    }
}
}
