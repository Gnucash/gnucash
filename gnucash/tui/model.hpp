// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include "book.hpp"
#include <unordered_map>
#include <stdexcept>

namespace tui
{
using std::string;
using std::vector;
inline string
safe (const char *s)
{
    auto valid = g_utf8_make_valid (s ? s : "", -1);
    string out;
    for (auto p = valid; *p; p = g_utf8_next_char (p))
    {
        auto c = g_utf8_get_char (p);
        if (g_unichar_iscntrl (c))
            out += ' ';
        else
            out.append (p, g_utf8_next_char (p) - p);
    }
    g_free (valid);
    return out;
}
inline string
fold (const string &s)
{
    auto lower = g_utf8_casefold (s.c_str (), -1);
    auto norm = g_utf8_normalize (lower, -1, G_NORMALIZE_ALL_COMPOSE);
    string result = norm ? norm : "";
    g_free (norm);
    g_free (lower);
    return result;
}
inline string
unit (gnc_commodity *c)
{
    return c ? safe (gnc_commodity_get_mnemonic (c)) : "";
}
inline string
fraction (gnc_numeric n)
{
    return std::to_string (n.num) + "/" + std::to_string (n.denom);
}
// Preserve exact amounts. Non-terminating decimals stay rational.
inline string
amount (gnc_numeric n)
{
    if (n.denom <= 0)
        return fraction (n);
    auto d = n.denom;
    int places = 0;
    while (d > 1 && d % 10 == 0)
    {
        d /= 10;
        ++places;
    }
    if (d != 1)
    {
        auto orig = n;
        if (!gnc_numeric_to_decimal (&n, nullptr) || n.denom <= 0 || !gnc_numeric_equal (n, orig))
            return fraction (orig);
        d = n.denom;
        places = 0;
        while (d > 1 && d % 10 == 0)
        {
            d /= 10;
            ++places;
        }
        if (d != 1)
            return fraction (orig);
    }
    auto s = std::to_string (n.num);
    bool neg = s.front () == '-';
    if (neg)
        s.erase (0, 1);
    while (int (s.size ()) <= places)
        s = "0" + s;
    if (places)
        s.insert (s.size () - places, ".");
    return neg ? "-" + s : s;
}
inline string
date (Transaction *t)
{
    auto d = xaccTransGetDatePostedGDate (t);
    char buf[32] = {};
    if (g_date_valid (&d))
        g_date_strftime (buf, sizeof buf, "%Y-%m-%d", &d);
    return buf;
}
inline string
description (Split *s)
{
    return safe (xaccTransGetDescription (xaccSplitGetParent (s)));
}
inline vector<Split *>
legs (Split *s)
{
    vector<Split *> v;
    if (s)
        for (auto p = xaccTransGetSplitList (xaccSplitGetParent (s)); p; p = p->next)
            v.push_back (static_cast<Split *> (p->data));
    return v;
}
struct Node
{
    Account *account;
    int parent, depth;
    string name, path, key;
    bool expanded = false, branch = false;
};
struct Location
{
    int id = 0, row = 0, leg = 0, pane = 0;
    string filter;
};
struct Model
{
    vector<Node> nodes;
    std::unordered_map<Account *, int> ids;
    vector<int> tree, hits;
    vector<Location> past, future;
    Location loc;
    void
    add (Account *account, int parent)
    {
        auto list = gnc_account_get_children_sorted (account);
        if (parent >= 0)
            nodes[parent].branch = list != nullptr;
        for (auto p = list; p; p = p->next)
        {
            auto a = static_cast<Account *> (p->data);
            auto name = safe (xaccAccountGetName (a));
            auto path = parent < 0 ? name : nodes[parent].path + ":" + name;
            int id = nodes.size ();
            ids[a] = id;
            nodes.push_back (
                { a, parent, parent < 0 ? 0 : nodes[parent].depth + 1, name, path, fold (path) });
            add (a, id);
        }
        g_list_free (list);
    }
    explicit Model (Account *root, const string &target, const string &search)
    {
        add (root, -1);
        if (nodes.empty ())
            throw std::runtime_error ("No accounts in book");
        int id = 0;
        if (!target.empty ())
        {
            auto it = std::find_if (nodes.begin (), nodes.end (),
                                    [&] (auto &n) { return n.path == target; });
            if (it == nodes.end ())
                throw std::runtime_error ("Account path not found");
            id = it - nodes.begin ();
        }
        else
            for (int i = 0; i < int (nodes.size ()); ++i)
                if (!xaccAccountGetSplits (nodes[i].account).empty ())
                {
                    id = i;
                    break;
                }
        select (id);
        loc.pane = target.empty () && search.empty () ? 0 : 1;
        filter (search);
    }
    void
    rebuild ()
    {
        tree.clear ();
        int hidden = 100000;
        for (int i = 0; i < int (nodes.size ()); ++i)
        {
            auto &n = nodes[i];
            if (n.depth > hidden)
                continue;
            tree.push_back (i);
            hidden = n.expanded ? 100000 : n.depth;
        }
    }
    void
    reveal ()
    {
        for (int p = nodes[loc.id].parent; p >= 0; p = nodes[p].parent)
            nodes[p].expanded = true;
        rebuild ();
    }
    auto &
    node () const
    {
        return nodes[loc.id];
    }
    const SplitsVec &
    splits () const
    {
        return xaccAccountGetSplits (node ().account);
    }
    int
    count () const
    {
        return loc.filter.empty () ? splits ().size () : hits.size ();
    }
    Split *
    at (int row) const
    {
        return splits ()[loc.filter.empty () ? row : hits[row]];
    }
    Split *
    current () const
    {
        return count () ? at (loc.row) : nullptr;
    }
    void
    filter (string query)
    {
        loc.filter = query;
        hits.clear ();
        loc.leg = 0;
        if (!query.empty ())
        {
            auto q = fold (query);
            const auto &v = splits ();
            for (int i = 0; i < int (v.size ()); ++i)
            {
                auto s = v[i];
                if (fold (description (s) + " " + safe (xaccSplitGetMemo (s)) + " "
                          + date (xaccSplitGetParent (s)))
                        .find (q)
                    != string::npos)
                    hits.push_back (i);
            }
        }
        loc.row = std::max (0, count () - 1);
    }
    void
    select (int id)
    {
        loc.id = id;
        reveal ();
        filter ("");
    }
    void
    remember ()
    {
        past.push_back (loc);
        future.clear ();
    }
    void
    history (bool back)
    {
        auto &src = back ? past : future;
        auto &dst = back ? future : past;
        if (src.empty ())
            return;
        dst.push_back (loc);
        auto saved = src.back ();
        src.pop_back ();
        loc.id = saved.id;
        reveal ();
        filter (saved.filter);
        loc = saved;
    }
    void
    jump (Split *s)
    {
        if (!s || s == current () || !ids.count (xaccSplitGetAccount (s)))
            return;
        auto id = ids.at (xaccSplitGetAccount (s));
        const auto &v = xaccAccountGetSplits (nodes[id].account);
        // The engine orders by posted date. Search only the equal-date range.
        auto when = xaccTransGetDate (xaccSplitGetParent (s));
        auto start = std::lower_bound (v.begin (), v.end (), when, [] (const Split *a, time64 t)
                                       { return xaccTransGetDate (xaccSplitGetParent (a)) < t; });
        auto it = start;
        while (it != v.end () && *it != s && xaccTransGetDate (xaccSplitGetParent (*it)) == when)
            ++it;
        if (it == v.end () || *it != s)
            it = std::find (v.begin (), v.end (), s);
        if (it == v.end ())
            return;
        remember ();
        select (id);
        loc.pane = 1;
        loc.row = it - v.begin ();
    }
    string
    path (Split *s) const
    {
        auto it = ids.find (xaccSplitGetAccount (s));
        return it == ids.end () ? "(no account)" : nodes[it->second].path;
    }
    vector<int>
    findAccounts (const string &query) const
    {
        auto q = fold (query);
        vector<int> result;
        for (int i = 0; i < int (nodes.size ()); ++i)
        {
            auto &key = nodes[i].key;
            auto p = key.c_str ();
            bool ok = true;
            for (auto c = q.c_str (); *c; c = g_utf8_next_char (c))
            {
                p = g_utf8_strchr (p, -1, g_utf8_get_char (c));
                if (!p)
                {
                    ok = false;
                    break;
                }
                p = g_utf8_next_char (p);
            }
            if (ok)
                result.push_back (i);
        }
        std::stable_partition (result.begin (), result.end (),
                               [&] (int i) { return nodes[i].key.find (q) != string::npos; });
        return result;
    }
};
}
