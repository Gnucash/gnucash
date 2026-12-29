/* SPDX-License-Identifier: GPL-2.0-or-later */
/** @file gnc-command-palette-match.hpp
 *  @brief Matching and ranking for the command palette. No GTK here,
 *  so it can be unit tested.
 */
#ifndef GNC_COMMAND_PALETTE_MATCH_HPP
#define GNC_COMMAND_PALETTE_MATCH_HPP

#include <cstddef>
#include <optional>
#include <string>
#include <vector>

namespace gnc::palette
{
enum class Kind
{
    account, invoice, bill, voucher, customer, vendor, employee, job, find,
    budget, scheduled, report, saved_report
};

struct Candidate
{
    Kind kind;
    std::string name;   /**< full account name, document ID or owner name */
    std::string detail; /**< shown beside the name, also searched */
};

struct Verb
{
    const char* word;
    Kind kind;
};

/** The commands, in the order the help lists them. */
const std::vector<Verb>& verbs ();

/** A typed line. A verb is chosen once its word, or an unambiguous
 *  abbreviation, is followed by a space: "inv 1041". Until then kind is
 *  empty and the palette shows help rather than names. */
struct Query
{
    std::optional<Kind> kind;
    std::string text; /**< what follows the verb, else the whole line */
};

Query parse (const std::string& line);

/** Indices into verbs() for the help: those the typed word abbreviates,
 *  or all of them if there is none. */
std::vector<std::size_t> suggest (const std::string& line);

/** The help before a verb is chosen: context links, then commands. */
struct Help
{
    std::vector<std::size_t> links; /**< indices into the words given */
    std::vector<std::size_t> verbs; /**< indices into verbs() */
};

/** The typed line narrows both by prefix. If it matches neither, both are
 *  listed in full; a word that matches nothing lists nothing. */
Help help (const std::string& line, const std::vector<std::string>& link_words);

/** Indices of the matching candidates, best first. Every word must appear
 *  in the name or detail, ignoring case. Words containing ':' also match
 *  account segments by prefix, so "exp:au:g" finds Expenses:Auto:Gas. */
std::vector<std::size_t> search (const std::vector<Candidate>& candidates,
                                 const Query& query, std::size_t limit);
}
#endif
