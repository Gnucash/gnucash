// SPDX-License-Identifier: GPL-2.0-or-later
#include "model.hpp"
#include <ftxui/component/component.hpp>
#include <ftxui/component/screen_interactive.hpp>
#include <ftxui/screen/string.hpp>
#include <ftxui/screen/terminal.hpp>
#include <iostream>

namespace tui
{
namespace
{
using namespace ftxui;
using std::to_string;
const Color mint = Color::RGB (102, 226, 192), navy = Color::RGB (15, 41, 57),
            sky = Color::RGB (137, 198, 255);
string
fit (string s, int width, bool right = false)
{
    if (width <= 0)
        return "";
    int n = string_width (s);
    if (n > width)
    {
        if (right)
            return string (width, '#');
        string line;
        for (auto &glyph : Utf8ToGlyphs (s))
        {
            if (string_width (line) + string_width (glyph) >= width)
                break;
            line += glyph;
        }
        s = line + "…";
        n = string_width (s);
    }
    auto pad = string (std::max (0, width - n), ' ');
    return right ? pad + s : s + pad;
}
int
first (int pos, int total, int height)
{
    return std::clamp (pos - height / 2, 0, std::max (0, total - height));
}
string
position (int i, int n)
{
    return to_string (n ? i + 1 : 0) + "/" + to_string (n);
}
Element
line (string s, bool selected, bool focused)
{
    auto el = text (s);
    if (!selected)
        return el;
    if (focused)
        return el | bgcolor (mint) | color (navy) | bold;
    return el | bgcolor (navy) | color (sky);
}
string
guid (Split *s)
{
    char b[GUID_ENCODING_LENGTH + 1];
    guid_to_string_buff (xaccSplitGetGUID (s), b);
    return b;
}
struct View : Model
{
    string filename, query, prior;
    int pick = 0, priorRow = 0, priorPane = 0, priorLeg = 0;
    bool zoom = false, top = false;
    enum Mode
    {
        normal,
        finder,
        search,
        help,
        inspect
    } mode
        = normal;
    vector<int> matches;
    View (Account *root, string file, string target, string q)
        : Model (root, target, q), filename (safe (file.c_str ()))
    {
    }
    int
    treeRow () const
    {
        return std::lower_bound (tree.begin (), tree.end (), loc.id) - tree.begin ();
    }
    string
    entry (int i, int w) const
    {
        auto s = at (i);
        auto t = xaccSplitGetParent (s);
        string transfer;
        if (w >= 85)
        {
            auto v = legs (s);
            transfer = v.size () == 2 ? path (v[0] == s ? v[1] : v[0])
                                      : "[" + to_string (v.size ()) + " splits]";
        }
        auto money = fit (amount (xaccSplitGetAmount (s)), 14, true) + " "
                     + fit (amount (xaccSplitGetBalance (s)), 15, true);
        return date (t) + " " + fit (description (s), w - 44 - (w >= 85 ? 25 : 0))
               + (w >= 85 ? " " + fit (transfer, 24) : "") + " "
               + string (1, xaccSplitGetReconcile (s)) + " " + money;
    }
    string
    detail (Split *s, int w) const
    {
        auto a = xaccSplitGetAccount (s);
        return fit (path (s), w - 40) + " " + fit (amount (xaccSplitGetAmount (s)), 14, true) + " "
               + fit (unit (a ? xaccAccountGetCommodity (a) : nullptr), 8) + " "
               + fit (amount (xaccSplitGetValue (s)), 15, true);
    }
    Element
    panel (int pane, int width, int height)
    {
        auto w = width - 2, h = height - 2;
        bool focus = loc.pane == pane;
        Elements rows;
        string title;
        if (pane == 0)
        {
            title = " Accounts ";
            int pos = treeRow (), b = first (pos, tree.size (), h);
            for (int i = b; i < std::min (int (tree.size ()), b + h); ++i)
            {
                auto &n = nodes[tree[i]];
                string label = string (n.depth * 2, ' ')
                               + (n.branch ? (n.expanded ? "▾ " : "▸ ") : "  ") + n.name;
                if (w >= 48)
                    label = fit (label, w - 24) + " "
                            + fit (amount (xaccAccountGetBalance (n.account)), 14, true) + " "
                            + fit (unit (xaccAccountGetCommodity (n.account)), 8);
                rows.push_back (line (fit (label, w), pos == i, focus));
            }
        }
        else if (pane == 1)
        {
            title = " Register · " + unit (xaccAccountGetCommodity (node ().account)) + " · "
                    + position (loc.row, count ()) + " ";
            rows.push_back (text ("Date       " + fit ("Description", w - 44 - (w >= 85 ? 25 : 0))
                                  + (w >= 85 ? " " + fit ("Transfer", 24) : "") + " R "
                                  + fit ("Amount", 14, true) + " " + fit ("Balance", 15, true))
                            | color (sky));
            --h;
            int b = first (loc.row, count (), h);
            for (int i = b; i < std::min (count (), b + h); ++i)
                rows.push_back (line (entry (i, w), i == loc.row, focus));
            if (!count ())
                rows.push_back (text (loc.filter.empty () ? " No direct postings" : " No matches")
                                | dim);
        }
        else
        {
            auto v = legs (current ());
            title = " Splits · " + position (loc.leg, v.size ()) + " ";
            if (!v.empty ())
            {
                auto currency = unit (xaccTransGetCurrency (xaccSplitGetParent (current ())));
                rows.push_back (text (fit ("Account", w - 40) + " " + fit ("Quantity", 14, true)
                                      + " " + fit ("Unit", 8) + " "
                                      + fit ("Value " + currency, 15, true))
                                | color (sky));
                h -= 2;
                int b = first (loc.leg, v.size (), h);
                for (int i = b; i < std::min (int (v.size ()), b + h); ++i)
                    rows.push_back (line (detail (v[i], w), i == loc.leg, focus));
                rows.push_back (filler ());
                rows.push_back (text (fit ("Memo  " + safe (xaccSplitGetMemo (v[loc.leg])), w))
                                | dim);
            }
        }
        rows.push_back (filler ());
        return window (text (title) | color (focus ? mint : sky) | bold, vbox (std::move (rows)))
               | size (WIDTH, EQUAL, width) | size (HEIGHT, EQUAL, height);
    }
    Element
    overlay (int w, int h)
    {
        Elements rows;
        if (mode == finder)
        {
            rows.push_back (text (" Jump to account   " + query + "▏") | color (mint) | bold);
            int b = first (pick, matches.size (), h - 2);
            for (int i = b; i < std::min (int (matches.size ()), b + h - 2); ++i)
            {
                auto &n = nodes[matches[i]];
                rows.push_back (
                    line (fit (n.path, w - 24) + " "
                              + fit (amount (xaccAccountGetBalance (n.account)), 14, true) + " "
                              + fit (unit (xaccAccountGetCommodity (n.account)), 8),
                          i == pick, true));
            }
            if (matches.empty ())
                rows.push_back (text (" No matching accounts"));
        }
        else if (mode == help)
        {
            for (auto s :
                 { " Navigation", " 1 2 3 / Tab    Accounts, register, splits",
                   " ↑ ↓ / k j      Move     PgUp PgDn     Page",
                   " ← → / h l      Collapse, parent, expand", " Home End gg G  First or last",
                   " Enter          Drill down or follow split",
                   " J              Jump or choose a destination", " Ctrl-O / ]     Back / forward",
                   " Ctrl-P         Fuzzy account finder",
                   " /              Filter text, memo or ISO date",
                   " Esc            Cancel, clear filter or unzoom",
                   " z              Maximise current pane",
                   " i              Inspect split    q   Quit" })
                rows.push_back (text (s));
        }
        else
        {
            auto v = legs (current ());
            auto s = loc.pane == 2 ? v[loc.leg] : current ();
            for (auto item : vector<string>{ "Split inspector", path (s), description (s),
                                             "GUID     " + guid (s),
                                             "Amount   " + fraction (xaccSplitGetAmount (s)),
                                             "Value    " + fraction (xaccSplitGetValue (s)),
                                             "Balance  " + fraction (xaccSplitGetBalance (s)),
                                             "Memo     " + safe (xaccSplitGetMemo (s)) })
                rows.push_back (text (fit (item, w)));
        }
        return vbox (std::move (rows)) | flex;
    }
    Element
    render ()
    {
        auto [w, h] = Terminal::Size ();
        if (w < 58 || h < 16)
            return text ("Resize to 58 x 16 or larger. q quits.");
        bool single = zoom || w < 94 || h < 19;
        Element body;
        if (mode == finder || mode == help || mode == inspect)
            body = overlay (w, h - 2);
        else if (single)
            body = panel (loc.pane, w, h - 2);
        else
        {
            int left = w >= 148 ? 50 : std::min (w / 3, 40), bottom = std::clamp (h / 3, 7, 12);
            body = hbox ({ panel (0, left, h - 2), vbox ({ panel (1, w - left, h - 2 - bottom),
                                                           panel (2, w - left, bottom) }) });
        }
        string status = " 1–3 Panes  ^P Find  / Filter  J Jump  ? Help  q Quit   " + filename;
        if (mode == search)
            status = " / " + query + "▏   " + to_string (count ()) + " matches";
        else if (mode == finder)
            status = " ↑ ↓ Select    Enter Open    Esc Cancel";
        else if (mode != normal)
            status = " Esc Close";
        else if (!loc.filter.empty ())
            status = " Filter  " + loc.filter + "    Esc Clear    ? Help";
        return vbox ({ text (fit (" RO  " + node ().path, w - 24) + " "
                             + fit (amount (xaccAccountGetBalance (node ().account)), 14, true)
                             + " " + fit (unit (xaccAccountGetCommodity (node ().account)), 8))
                           | bgcolor (navy) | color (mint) | bold,
                       body | flex, text (fit (status, w)) | bgcolor (navy) | color (sky) });
    }
    void
    moveBy (int d)
    {
        auto step = [d] (int pos, int n) { return std::clamp (pos + d, 0, std::max (0, n - 1)); };
        if (loc.pane == 0)
            select (tree[step (treeRow (), tree.size ())]);
        else if (loc.pane == 1)
        {
            loc.row = step (loc.row, count ());
            loc.leg = 0;
        }
        else
            loc.leg = step (loc.leg, legs (current ()).size ());
    }
    void
    input (Event e)
    {
        if (e == Event::Escape)
        {
            if (mode == search)
            {
                filter (prior);
                loc.row = priorRow;
                loc.pane = priorPane;
                loc.leg = priorLeg;
            }
            mode = normal;
            return;
        }
        if (e == Event::Return)
        {
            if (mode == finder)
            {
                if (matches.empty ())
                    return;
                remember ();
                select (matches[pick]);
                loc.pane = 1;
            }
            mode = normal;
            return;
        }
        if (mode == finder && (e == Event::ArrowUp || e == Event::ArrowDown))
        {
            pick = std::clamp (pick + (e == Event::ArrowDown ? 1 : -1), 0,
                               std::max (0, int (matches.size ()) - 1));
            return;
        }
        if (e == Event::Backspace && !query.empty ())
            query.resize (g_utf8_find_prev_char (query.data (), query.data () + query.size ())
                          - query.data ());
        else if (e.is_character ())
            query += safe (e.character ().c_str ());
        else
            return;
        if (mode == finder)
        {
            matches = findAccounts (query);
            pick = 0;
        }
        else
            filter (query);
    }
    bool
    key (Event e, ScreenInteractive &screen)
    {
        if (mode == search || mode == finder)
        {
            input (e);
            return true;
        }
        if (mode != normal)
        {
            if (e == Event::Escape || e == Event::Return || e == Event::q
                || e == Event::Character ('?') || e == Event::i)
                mode = normal;
            return true;
        }
        auto ch = e.is_character () ? e.character () : "";
        bool twice = top && ch == "g";
        top = ch == "g" && !twice;
        if (ch == "q")
            screen.Exit ();
        else if (ch == "?")
            mode = help;
        else if (ch == "i" && current ())
            mode = inspect;
        else if (ch == "z")
            zoom = !zoom;
        else if (e == Event::CtrlP)
        {
            mode = finder;
            query.clear ();
            matches = findAccounts ("");
            pick = 0;
        }
        else if (ch == "/")
        {
            mode = search;
            prior = loc.filter;
            query = prior;
            priorRow = loc.row;
            priorPane = loc.pane;
            priorLeg = loc.leg;
            loc.pane = 1;
        }
        else if (e == Event::CtrlO || ch == "[")
            history (true);
        else if (ch == "]")
            history (false);
        else if (e == Event::Escape)
        {
            if (!loc.filter.empty ())
                filter ("");
            else if (zoom)
                zoom = false;
            else
                loc.pane = std::max (0, loc.pane - 1);
        }
        else if (ch == "1" || ch == "2" || ch == "3")
            loc.pane = ch[0] - '1';
        else if (e == Event::Tab || e == Event::TabReverse)
            loc.pane = (loc.pane + (e == Event::Tab ? 1 : 2)) % 3;
        else if (ch == "j" || e == Event::ArrowDown)
            moveBy (1);
        else if (ch == "k" || e == Event::ArrowUp)
            moveBy (-1);
        else if (e == Event::Home || twice)
            moveBy (-1000000000);
        else if (e == Event::End || ch == "G")
            moveBy (1000000000);
        else if (e == Event::PageUp || e == Event::PageDown)
            moveBy ((e == Event::PageUp ? -1 : 1) * std::max (1, Terminal::Size ().dimy / 2));
        else if (ch == "h" || e == Event::ArrowLeft)
        {
            if (loc.pane)
                --loc.pane;
            else if (node ().expanded)
            {
                nodes[loc.id].expanded = false;
                rebuild ();
            }
            else if (node ().parent >= 0)
                select (node ().parent);
        }
        else if (ch == "l" || e == Event::ArrowRight)
        {
            if (!loc.pane && node ().branch)
            {
                if (node ().expanded)
                    moveBy (1);
                else
                {
                    nodes[loc.id].expanded = true;
                    rebuild ();
                }
            }
            else
                loc.pane = std::min (2, loc.pane + 1);
        }
        else if (ch == "J" || e == Event::Return || ch == " ")
        {
            if (!loc.pane && ch != "J")
            {
                loc.pane = 1;
                return true;
            }
            auto v = legs (current ());
            if (v.empty ())
                return true;
            if (ch == " ")
                loc.pane = loc.pane == 2 ? 1 : 2;
            else if (loc.pane == 2)
                jump (v[loc.leg]);
            else if (ch == "J" && v.size () == 2)
                jump (v[0] == current () ? v[1] : v[0]);
            else
            {
                loc.pane = 2;
                loc.leg = v.size () > 1 && v[0] == current () ? 1 : 0;
            }
        }
        return true;
    }
};
}
}
int
browse (Account *root, std::string file, std::string target, std::string search, bool snapshot)
{
    tui::View view (root, file, target, search);
    if (snapshot)
    {
        std::cout << view.node ().path << "  "
                  << tui::unit (xaccAccountGetCommodity (view.node ().account)) << "  "
                  << view.count () << " postings\n";
        for (int i = std::max (0, view.count () - 20); i < view.count (); ++i)
            std::cout << view.entry (i, 110) << '\n';
        for (auto s : tui::legs (view.current ()))
            std::cout << view.detail (s, 110) << '\n';
        return 0;
    }
    auto screen = ftxui::ScreenInteractive::Fullscreen ();
    auto app = ftxui::Renderer ([&] { return view.render (); })
               | ftxui::CatchEvent ([&] (ftxui::Event e) { return view.key (e, screen); });
    screen.Loop (app);
    return 0;
}
