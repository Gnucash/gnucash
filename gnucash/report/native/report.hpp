// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once

#include <gnc-engine.h>
#include <gnc-numeric.h>
#include <gnc-date.h>
#include <functional>
#include <iosfwd>
#include <string>
#include <variant>
#include <vector>

namespace gnc::report
{
struct Period
{
    std::string label;
    time64 start;
    time64 end; // inclusive, including transactions posted at 23:59:59
};

struct Options
{
    std::string report;
    std::string start;
    std::vector<std::string> ends;
    bool omit_zero = false;
    std::string currency {};
    std::string price_source {"before"};
};

struct Link
{
    std::string text;
    std::string guid;
    enum class Target { account, transaction } target;
};

using Cell = std::variant<std::string, Link, gnc_numeric>;
using Row = std::vector<Cell>;
using Sink = std::function<void (const Row&)>;

enum class Chart { none, bar, line };

struct Definition
{
    const char* name;
    const char* guid;
    const char* title;
    void (*generate) (QofBook*, const std::vector<Period>&, const Options&, const Sink&);
    Chart chart = Chart::none;
};

const std::vector<Definition>& registry ();
const Definition& lookup (const std::string&);
std::vector<Period> periods (const Options&);
Options load_config (const std::string& filename);
Options deserialize (const std::string&);
std::string serialize (const Options&);
void write_chart_library (std::ostream&);
void render (QofBook*, const Options&, const std::string& format, std::ostream&);
int run (const std::string& file, const Options&, const std::string& format, const std::string& output);
}
