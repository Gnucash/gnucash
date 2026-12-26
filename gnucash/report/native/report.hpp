// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once

#include <gnc-engine.h>
#include <gnc-numeric.h>
#include <gnc-date.h>
#include <functional>
#include <iosfwd>
#include <string>
#include <optional>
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

// Settings for the Scheme Transaction Report's single-line split view.
struct TransactionFilters
{
    std::string reconcile {"all"};
    std::string voids {"non-void-only"};
    std::string closing {"exclude-closing"};
};

struct SortKey
{
    std::string key;
    std::string order {"ascend"};
    std::string interval {"monthly"};
    bool subtotal = false;
};

struct TransactionSort
{
    SortKey primary {"account-name", "ascend", "monthly", true};
    SortKey secondary {"register-order"};
    bool grand_total = true;
};

struct Options
{
    std::string report;
    std::string start;
    std::vector<std::string> ends;
    bool omit_zero = false;
    std::string currency {};
    std::string price_source {"before"};
    std::string stylesheet {"plain"};
    std::string title {};
    std::vector<std::string> account_guids {};
    std::optional<TransactionFilters> transaction_filters {};
    std::optional<TransactionSort> transaction_sort {};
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
std::vector<Period> periods (const Options&, time64 today = gnc_time64_get_today_end ());
void save_config (const std::string& filename, const Options&);
Options load_config (const std::string& filename);
Options deserialize (const std::string&);
std::string serialize (const Options&);
void write_chart_library (std::ostream&);

// A report owns its settings. Relative dates resolve on refresh. Each render
// reads the current book and retains no engine objects between refreshes.
class Report
{
public:
    explicit Report (Options);
    const char* title () const { return m_options.title.empty () ? m_definition.title : m_options.title.c_str (); }
    const Options& options () const { return m_options; }
    void render (QofBook*, const std::string& format, std::ostream&) const;

private:
    Options m_options;
    const Definition& m_definition;
};

int migrate (const std::string& file, const std::string& guid, const Options& defaults, const std::string& output);
int run (const std::string& file, const Options&, const std::string& format, const std::string& output);
}
