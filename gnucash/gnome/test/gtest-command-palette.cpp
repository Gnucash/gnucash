/* SPDX-License-Identifier: GPL-2.0-or-later */
#include <gtest/gtest.h>

#include "gnc-command-palette-match.hpp"

using namespace gnc::palette;

namespace
{
const std::vector<Candidate> book
{
    {Kind::account, "Assets:Receivable", ""},
    {Kind::account, "Expenses:Auto", "car"},
    {Kind::account, "Expenses:Auto:Gas", "fuel"},
    {Kind::account, "Expenses:Bills", ""},
    {Kind::invoice, "INV-1052", "Kingfisher Cafe"},
    {Kind::bill, "SP-7781", "Swan Paper Co"},
    {Kind::customer, "Kingfisher Cafe", "C001"},
    {Kind::vendor, "Caf\u00c9 South", "V001"},
};

std::vector<std::string> names (const std::string& line, std::size_t limit = 20)
{
    std::vector<std::string> result;
    for (auto i : search (book, parse (line), limit))
        result.push_back (book[i].name);
    return result;
}
using Names = std::vector<std::string>;
}

TEST(CommandPalette, verb_must_be_chosen)
{
    // Without a verb and a space there is nothing to list.
    for (auto line : {"", "   ", "inv", "invoices", "gas", "exp:au:g", "v ", "zz top"})
        EXPECT_FALSE (parse (line).kind) << line;
    EXPECT_EQ (parse ("inv 1052").kind, Kind::invoice);
    EXPECT_EQ (parse ("i ").kind, Kind::invoice);
    EXPECT_EQ (parse ("ve swan").kind, Kind::vendor);
    EXPECT_EQ (parse ("  CUSTOMERS  king fisher ").text, "king fisher");
    EXPECT_EQ (parse ("find  rent").kind, Kind::find);
    EXPECT_EQ (parse ("find  rent").text, "rent");
    EXPECT_EQ (parse ("bill ").kind, Kind::bill);
}

TEST(CommandPalette, help)
{
    auto help = [](const char* line)
    {
        std::vector<std::string> result;
        for (auto i : suggest (line))
            result.push_back (verbs ()[i].word);
        return result;
    };
    EXPECT_EQ (help (""), help ("nonsense"));
    EXPECT_EQ (help ("").size (), verbs ().size ());
    EXPECT_EQ (help ("V"), (Names{"vouchers", "vendors"}));
    EXPECT_EQ (help ("inv"), Names{"invoices"});
}

TEST(CommandPalette, matching)
{
    EXPECT_EQ (names ("acc exp:au:g"), Names{"Expenses:Auto:Gas"});
    EXPECT_EQ (names ("acc fuel"), Names{"Expenses:Auto:Gas"});
    EXPECT_EQ (names ("acc auto gas"), Names{"Expenses:Auto:Gas"});
    EXPECT_EQ (names ("acc bills"), Names{"Expenses:Bills"});
    EXPECT_EQ (names ("acc nothing"), Names{});
    EXPECT_EQ (names ("vendor caf\u00e9"), Names{"Caf\u00c9 South"});
    EXPECT_EQ (names ("inv kingfisher"), Names{"INV-1052"});
    EXPECT_EQ (names ("cus king"), Names{"Kingfisher Cafe"});
    EXPECT_EQ (names ("bills "), Names{"SP-7781"});
    EXPECT_EQ (names ("acc expenses", 2), (Names{"Expenses:Auto", "Expenses:Bills"}));
    EXPECT_EQ (names ("acc ").size (), 4u);
}

TEST(CommandPalette, context_links)
{
    const std::vector<std::string> links{"invoice", "owner", "account"};
    auto run = [&](const char* line)
    {
        std::vector<std::string> result;
        const auto h = help (line, links);
        for (auto i : h.links)
            result.push_back (links[i]);
        for (auto i : h.verbs)
            result.push_back (verbs ()[i].word);
        return result;
    };
    EXPECT_EQ (run ("").size (), 3 + verbs ().size ());
    EXPECT_EQ (run ("inv"), (Names{"invoice", "invoices"}));
    EXPECT_EQ (run ("ow"), Names{"owner"});
    EXPECT_EQ (run ("sx"), Names{"sx"});
    EXPECT_EQ (run ("s"), (Names{"sx", "saved-reports"}));
    EXPECT_EQ (run ("zz"), Names{});
    // With an argument it is the command, not the link.
    EXPECT_EQ (parse ("account Cash").kind, Kind::account);
}
