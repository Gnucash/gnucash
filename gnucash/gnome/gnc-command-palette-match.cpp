/* SPDX-License-Identifier: GPL-2.0-or-later */
#include "gnc-command-palette-match.hpp"

#include <glib.h>

#include <algorithm>
#include <sstream>
#include <tuple>

namespace gnc::palette
{
namespace
{
std::string fold (const std::string& s)
{
    auto folded = g_utf8_casefold (s.c_str (), -1);
    std::string result{folded};
    g_free (folded);
    return result;
}

std::vector<std::string> split (const std::string& s, char delimiter)
{
    std::vector<std::string> parts;
    std::istringstream stream{s};
    for (std::string part; std::getline (stream, part, delimiter);)
        parts.push_back (part);
    return parts;
}

std::vector<std::string> words (const std::string& s)
{
    std::istringstream stream{s};
    std::vector<std::string> result;
    for (std::string word; stream >> word;)
        result.push_back (word);
    return result;
}

bool starts_with (const std::string& s, const std::string& prefix)
{
    return s.compare (0, prefix.size (), prefix) == 0;
}

/* Each part of "a:b" must prefix a later segment of the name, in order. */
bool segments_match (const std::string& name, const std::string& word)
{
    const auto segments = split (name, ':');
    auto segment = segments.begin ();
    for (const auto& part : split (word, ':'))
    {
        segment = std::find_if (segment, segments.end (), [&](const auto& s)
                                { return starts_with (s, part); });
        if (segment == segments.end ())
            return false;
        ++segment;
    }
    return true;
}

bool starts_word (const std::string& name, const std::string& word)
{
    for (auto at = name.find (word); at != std::string::npos; at = name.find (word, at + 1))
        if (at == 0 || name[at - 1] == ':' || name[at - 1] == ' ' || name[at - 1] == '-')
            return true;
    return false;
}

/* Lower is better; no value means the candidate does not match. */
std::optional<int> score (const std::string& name, const std::string& detail,
                          const std::string& text, const std::vector<std::string>& terms)
{
    bool by_segment = false;
    for (const auto& term : terms)
    {
        if (name.find (term) != std::string::npos || detail.find (term) != std::string::npos)
            continue;
        if (term.find (':') == std::string::npos || !segments_match (name, term))
            return {};
        by_segment = true;
    }
    if (terms.empty () || name == text)
        return 0;
    if (starts_with (name, text))
        return 1;
    if (starts_word (name, terms.front ()) || by_segment)
        return 2;
    if (name.find (terms.front ()) != std::string::npos)
        return 3;
    return 4;
}
}

const std::vector<Verb>& verbs ()
{
    static const std::vector<Verb> list
    {
        {"accounts", Kind::account}, {"invoices", Kind::invoice},
        {"bills", Kind::bill}, {"vouchers", Kind::voucher},
        {"customers", Kind::customer}, {"vendors", Kind::vendor},
        {"employees", Kind::employee}, {"jobs", Kind::job}, {"find", Kind::find},
        {"budgets", Kind::budget}, {"sx", Kind::scheduled},
        {"reports", Kind::report}, {"saved-reports", Kind::saved_report}
    };
    return list;
}

Query parse (const std::string& line)
{
    const auto start = line.find_first_not_of (' ');
    if (start == std::string::npos)
        return {};
    const auto trimmed = line.substr (start, line.find_last_not_of (' ') - start + 1);
    const auto space = line.find (' ', start);
    if (space != std::string::npos)
    {
        const auto word = line.substr (start, space - start);
        const auto matches = suggest (word);
        // suggest() returns everything for an unknown word.
        if (matches.size () == 1 && starts_with (verbs ()[matches[0]].word, fold (word)))
        {
            const auto rest = line.find_first_not_of (' ', space);
            const auto kind = verbs ()[matches[0]].kind;
            if (rest == std::string::npos)
                return {kind, ""};
            return {kind, trimmed.substr (rest - start)};
        }
    }
    return {{}, trimmed};
}

std::vector<std::size_t> suggest (const std::string& line)
{
    const auto typed = words (fold (line));
    std::vector<std::size_t> matching, all;
    for (std::size_t i = 0; i < verbs ().size (); ++i)
    {
        all.push_back (i);
        if (typed.size () == 1 && starts_with (verbs ()[i].word, typed[0]))
            matching.push_back (i);
    }
    return matching.empty () ? all : matching;
}

Help help (const std::string& line, const std::vector<std::string>& link_words)
{
    const auto start = line.find_first_not_of (' ');
    const auto typed = start == std::string::npos ? std::string{}
                       : fold (line.substr (start));
    Help result;
    for (std::size_t i = 0; i < link_words.size (); ++i)
        if (starts_with (fold (link_words[i]), typed))
            result.links.push_back (i);
    result.verbs = suggest (line);
    const bool named = !typed.empty () && result.verbs.size () < verbs ().size ();
    if (!typed.empty () && !named && !result.links.empty ())
        result.verbs.clear ();
    /* Listing everything for a word that matches nothing would let Enter
     * run something unrelated to it. */
    if (!typed.empty () && !named && result.links.empty ())
        result.verbs.clear ();
    return result;
}

std::vector<std::size_t> search (const std::vector<Candidate>& candidates,
                                 const Query& query, std::size_t limit)
{
    const auto text = fold (query.text);
    const auto terms = words (text);
    std::vector<std::tuple<int, std::size_t, std::string, std::size_t>> matches;
    for (std::size_t i = 0; i < candidates.size (); ++i)
    {
        const auto& c = candidates[i];
        if (query.kind && c.kind != *query.kind)
            continue;
        const auto name = fold (c.name);
        if (const auto rank = score (name, fold (c.detail), text, terms))
            matches.emplace_back (*rank, terms.empty () ? 0 : name.size (), name, i);
    }
    std::sort (matches.begin (), matches.end ());
    std::vector<std::size_t> result;
    for (std::size_t i = 0; i < matches.size () && i < limit; ++i)
        result.push_back (std::get<3> (matches[i]));
    return result;
}
}
