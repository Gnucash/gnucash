// SPDX-License-Identifier: GPL-2.0-or-later
#include <gtest/gtest.h>

#include <tuple>

#include "shell-core.hpp"

using namespace gnc::shell;

namespace
{
struct Named : Item
{
    std::string name;
    explicit Named (std::string n) : name{std::move (n)} {}
};
Ref named (const char* n) { return std::make_shared<Named> (n); }

Commands sample ()
{
    Menu menu;
    menu.local ();
    history_commands (menu, true, true);
    menu.global ();
    shell_commands (menu, help_form ({"period"}, "period"), "period");
    return menu.entries ();
}
}

TEST(ShellCore, parse)
{
    const auto entries = sample ();
    EXPECT_EQ (parse_command (entries, "  ").op, Op::empty);
    EXPECT_EQ (parse_command (entries, "12").n, 12);
    EXPECT_EQ (parse_command (entries, "]").repr, "(page 1)");
    EXPECT_EQ (parse_command (entries, "bac").op, Op::back);
    EXPECT_EQ (parse_command (entries, "? period").repr, "(help period)");
    EXPECT_EQ (parse_command (entries, "set col OFF").repr, "(colour off)");
    EXPECT_THROW (parse_command (entries, "set screen o"), ShellError);
    EXPECT_THROW (parse_command (entries, "back now"), ShellError);
    EXPECT_THROW (parse_command (entries, "debug eval"), ShellError);
    EXPECT_THROW (parse_command (entries, std::string (4097, 'a')), ShellError);
}

TEST(ShellCore, completion)
{
    const auto entries = sample ();
    EXPECT_EQ (completions (entries, "wh", "wh"), std::vector<std::string>{"where"});
    EXPECT_EQ (completions (entries, "set sc", "sc"), std::vector<std::string>{"screen"});
    EXPECT_TRUE (completions (entries, "nonsense x", "x").empty ());
}

TEST(ShellCore, navigation)
{
    Stack stack{make_frame (named ("home"), {named ("a"), named ("b")})};
    auto child = open_index (stack, 1);
    EXPECT_EQ (child.back ()->room, (*stack.back ()->index)[0]);
    auto sibling = move_sibling (child, 1);
    EXPECT_EQ (sibling.back ()->room, (*stack.back ()->index)[1]);
    EXPECT_THROW (move_sibling (sibling, 1), ShellError);
    EXPECT_THROW (open_index (stack, 3), ShellError);
    pop_frame (sibling);
    EXPECT_FALSE (sibling.back ()->selection);
    EXPECT_FALSE (stack.back ()->selection);
}

TEST(ShellCore, text)
{
    EXPECT_EQ (display_lines ("12345\n\n", 4), 3);
    EXPECT_EQ (display_lines ("\x1b[1mab\x1b[0m", 2), 1);
    EXPECT_EQ (fit_text ("abcdef", 4), "abc\u2026");
    EXPECT_EQ (paginate ("a\nb\nc\n", 80, 2), (std::vector<std::string>{"a\nb\n", "c\n"}));
    EXPECT_EQ (clean ("a\x1b" "b\n"), "a b ");
}

TEST(ShellCore, screen)
{
    EXPECT_EQ (narrative_mode ("brief", false, false), "full");
    EXPECT_EQ (narrative_mode ("brief", true, false), "brief");
    EXPECT_TRUE (screen_policy ("visit", "auto", true, true).clear);
    EXPECT_FALSE (screen_policy ("visit", "off", true, true).clear);
    EXPECT_FALSE (screen_policy ("visit", "auto", false, true).header);
}

// Drive the whole shell with a small non-GnuCash application: a tree of
// shelves and books. This doubles as the example of how to use the core.
namespace
{
struct Shelf : Item
{
    std::string name;
    Refs children;
    Shelf (std::string n, Refs c = {}) : name{std::move (n)}, children{std::move (c)} {}
};
const Shelf& shelf (const Item& item) { return dynamic_cast<const Shelf&> (item); }
Ref make_shelf (const char* name, Refs children = {})
{
    return std::make_shared<Shelf> (name, std::move (children));
}

class Library : public App
{
public:
    Ref home () override { return m_home; }
    std::string title (const Item& room) override { return shelf (room).name; }
    Commands commands (const Ref&, const std::vector<Link>&, bool history, bool sibling,
                       const std::string&) override
    {
        Menu menu;
        menu.add ("open", "Open by name",
                  named_form ("[<name>]", [](const Command&) { return Plan{Op::app, "(list)"}; },
                              {}), "item");
        menu.local ();
        menu.simple ("list", "List contents", {Op::app, "(list)"});
        history_commands (menu, sibling, history);
        menu.global ();
        if (history)
            menu.simple ("home", "Library", {Op::home, "(home)"});
        shell_commands (menu, help_form ({}, "list"));
        return menu.entries ();
    }
    Contents contents (const Ref& room, const Frame*) override
    {
        return show (room, shelf (*room).children, "Nothing here.");
    }
    Choice find (const Ref& room, const std::string&, const std::string& name) override
    {
        Choice choice{"shelf", {}, ""};
        for (const auto& x : shelf (*room).children)
            if (shelf (*x).name.find (name) != std::string::npos)
                choice.rooms.push_back (x);
        return choice;
    }
    std::vector<std::string> names (const Ref& room, const std::string&) override
    {
        std::vector<std::string> result;
        for (const auto& x : shelf (*room).children)
            result.push_back (shelf (*x).name);
        return result;
    }
    void execute (Shell& sh, const Plan&) override
    {
        sh.show (shelf (*sh.room ()).children, "Nothing here.");
    }
private:
    Ref m_home = make_shelf ("library",
                             {make_shelf ("fiction", {make_shelf ("Emma"), make_shelf ("Dune")}),
                              make_shelf ("science", {make_shelf ("Cosmos")})});
};

std::string transcript (std::vector<std::string> lines)
{
    Library library;
    size_t next = 0;
    Capture capture;
    run_shell (library, [&](const std::string&) -> std::optional<std::string>
    {
        if (next == lines.size ())
            return {};
        return lines[next++];
    });
    return capture.str ();
}

bool has (const std::string& text, const char* part)
{
    return text.find (part) != std::string::npos;
}
}

TEST(ShellCore, another_application)
{
    EXPECT_EQ (transcript ({"list"}), "[1] fiction\n[2] science\n");
    EXPECT_TRUE (has (transcript ({"list", "1", "list"}), "[2] Dune"));
    EXPECT_TRUE (has (transcript ({"open sci"}), "[1] Cosmos"));
    EXPECT_TRUE (has (transcript ({"list", "1", "next"}), "Cosmos"));
    EXPECT_TRUE (has (transcript ({"list", "1", "back", "back"}), "Unknown command"));
    EXPECT_TRUE (has (transcript ({"9"}), "Choose a listed number."));
    EXPECT_TRUE (has (transcript ({"open zzz"}), "No matching shelf."));
    EXPECT_TRUE (has (transcript ({"help"}), "Commands for library"));
    EXPECT_TRUE (has (transcript ({"debug"}), "kind       room"));
    EXPECT_EQ (transcript ({"quit", "list"}), "");
}

namespace
{
struct Number : Item
{
    int n;
    explicit Number (int v) : n{v} {}
};
int value (const Ref& r) { return dynamic_cast<const Number&> (*r).n; }
struct FixedSize
{
    FixedSize (int width, int height) { override_terminal_size ({{width, height}}); }
    ~FixedSize () { override_terminal_size ({}); }
};
}

TEST(ShellScreen, pages_build_only_the_rows_shown)
{
    FixedSize size{100, 10};
    std::vector<std::tuple<int, size_t, bool>> calls;
    int built = 0;
    FramePtr current;
    Body body = [&](const Refs& xs, int first, bool last)
    {
        calls.insert (calls.begin (), {first, xs.size (), last});
        say ("Title");
        for (const auto& x : xs)
            say (std::to_string (value (x)));
        if (last)
            say ("Footer");
    };
    auto listing = [&](int n)
    {
        Refs rows;
        for (int i = 1; i <= n; ++i)
            rows.push_back (std::make_shared<Number> (i));
        auto frame = std::make_shared<Frame> (*make_frame (std::make_shared<Number> (0), rows));
        frame->body = body;
        frame->build = [&](const Ref& x) -> Ref
        {
            ++built;
            return std::make_shared<Number> (value (x) * 2);
        };
        return FramePtr{frame};
    };
    auto draw = [&](FramePtr frame, const char* reason, std::optional<int> direction)
    {
        Capture capture;
        current = present_screen (frame, reason, {}, "", "", "", "", direction);
        return capture.str ();
    };
    using Calls = decltype (calls);

    draw (listing (100000), "listing", {});
    EXPECT_EQ (calls, (Calls{{1, 7, false}}));
    EXPECT_EQ (built, 7);
    auto opened = open_index ({current}, 100000);
    EXPECT_EQ (value (opened.back ()->room), 200000);
    EXPECT_EQ (value (opened[0]->selection->second), 200000);
    EXPECT_EQ (built, 8);
    draw (current, "page", 1);
    draw (current, "back", {});
    EXPECT_EQ (built, 15);
    EXPECT_EQ (calls, (Calls{{8, 7, false}, {1, 7, false}}));

    // The final footer spills onto a second screen. Both directions
    // within the group reuse its formatted rows.
    draw (listing (14), "listing", {});
    const auto page = draw (current, "page", 1);
    EXPECT_TRUE (has (page, "Page 2/2 (1/2)"));
    EXPECT_TRUE (has (draw (current, "page", 1), "Footer"));
    EXPECT_EQ (draw (current, "page", -1), page);
    EXPECT_EQ (calls.size (), 4u);
    EXPECT_EQ (calls.front (), (std::tuple<int, size_t, bool>{8, 7, true}));
}

TEST(ShellScreen, text_reflows_on_resize)
{
    auto frame = make_frame (std::make_shared<Number> (0));
    auto draw = [&](int height, const std::string& text, std::optional<int> direction)
    {
        FixedSize size{100, height};
        Capture capture;
        frame = present_screen (frame, direction ? "page" : "listing", {}, text, "", "", "",
                                direction);
        return capture.str ();
    };
    std::string text;
    for (int i = 1; i <= 25; ++i)
        text += std::to_string (i) + "\n";
    draw (10, text, {});
    EXPECT_EQ (draw (10, "", 1).rfind ("9\n", 0), 0u);
    EXPECT_EQ (draw (6, "", 1).rfind ("13\n", 0), 0u);
    EXPECT_EQ (frame->pages->parts.size (), 7u);
    EXPECT_EQ (draw (6, "", -1).rfind ("9\n", 0), 0u);
}

TEST(ShellScreen, policy)
{
    auto flags = [](const char* reason, const char* mode, bool terminal, bool moved)
    {
        const auto p = screen_policy (reason, mode, terminal, moved);
        return std::string{p.clear ? "c" : ""} + (p.header ? "h" : "") + (p.menus ? "m" : "");
    };
    for (auto reason : {"dates", "page", "clear"})
        EXPECT_EQ (flags (reason, "auto", true, false), "chm") << reason;
    EXPECT_EQ (flags ("dates", "off", true, false), "hm");
    EXPECT_EQ (flags ("back", "auto", true, true), "chm");
    EXPECT_EQ (flags ("listing", "auto", true, false), "");
    EXPECT_EQ (flags ("listing", "on", true, false), "chm");
    EXPECT_EQ (flags ("clear", "auto", false, false), "m");
    EXPECT_EQ (narrative_mode ("brief", true, false), "brief");
    EXPECT_EQ (narrative_mode ("brief", false, false), "full");
    EXPECT_EQ (narrative_mode ("verbose", true, false), "full");
    EXPECT_EQ (narrative_mode ("superbrief", false, false), "brief");
    EXPECT_EQ (narrative_mode ("superbrief", true, true), "full");
}
