// SPDX-License-Identifier: GPL-2.0-or-later
#include "report.hpp"
#include <boost/json/src.hpp>
#include <algorithm>
#include <memory>
#include <ostream>
#include <sstream>
#include <stdexcept>

namespace gnc::report
{
namespace json = boost::json;
namespace
{
std::string
decimal (gnc_numeric n)
{
    if (n.num == 0)
        return "0";
    if (!gnc_numeric_to_decimal (&n, nullptr) || n.denom <= 0)
        return std::to_string (n.num) + "/" + std::to_string (n.denom);
    auto places = std::to_string (n.denom).size () - 1;
    auto digits = std::to_string (n.num);
    if (!places)
        return digits;
    size_t sign = n.num < 0;
    if (digits.size () <= sign + places)
        digits.insert (sign, sign + places + 1 - digits.size (), '0');
    digits.insert (digits.size () - places, ".");
    return digits;
}

std::string
text (const Cell& cell)
{
    if (auto link = std::get_if<Link> (&cell))
        return link->text;
    if (auto value = std::get_if<gnc_numeric> (&cell))
        return decimal (*value);
    return std::get<std::string> (cell);
}

std::string
escape (const std::string& str)
{
    std::unique_ptr<char, decltype (&g_free)> escaped {g_markup_escape_text (str.c_str (), str.size ()), g_free};
    return escaped.get ();
}

class ChartWriter
{
    json::array labels;
    json::array datasets;
    std::string unit;
    unsigned index = 0;

public:
    void flush (std::ostream& out, Chart type)
    {
        if (datasets.empty ())
            return;
        json::object data {{"labels", labels}, {"datasets", std::move (datasets)}};
        json::object options {{"animation", false}};
        auto config = json::serialize (json::object {{"type", type == Chart::bar ? "bar" : "line"},
                                                   {"data", std::move (data)}, {"options", std::move (options)}});
        out << "<h2>" << escape (unit) << "</h2><div><canvas id=\"plot" << index << "\"></canvas></div>\n"
            << "<script>new Chart(document.getElementById('plot" << index << "'),";
        for (char c : config)
            if (c == '<')
                out << "\\u003c";
            else
                out << c;
        out << ");</script>\n";
        ++index;
        datasets.clear ();
    }

    void append (const Row& row, bool header, std::ostream& out, Chart type)
    {
        if (header)
        {
            for (size_t i = 2; i < row.size (); ++i)
                labels.emplace_back (text (row[i]));
            return;
        }
        if (unit != text (row[0]))
        {
            flush (out, type);
            unit = text (row[0]);
        }
        json::array values;
        for (size_t i = 2; i < row.size (); ++i)
            values.emplace_back (gnc_numeric_to_double (std::get<gnc_numeric> (row[i])));
        datasets.emplace_back (json::object {{"label", text (row[1])}, {"data", std::move (values)}});
    }
};

json::value
json_cell (const Cell& cell)
{
    if (auto n = std::get_if<gnc_numeric> (&cell))
        return {{"num", std::to_string (n->num)}, {"denom", std::to_string (n->denom)}};
    if (auto link = std::get_if<Link> (&cell))
        return {{"text", link->text}, {"guid", link->guid}, {"type", link->target == Link::Target::account ? "account" : "transaction"}};
    return json::value (std::get<std::string> (cell));
}

void
html_cell (std::ostream& out, const Cell& cell)
{
    if (auto link = std::get_if<Link> (&cell))
    {
        out << "<a href=\"gnc-register:" << (link->target == Link::Target::account ? "acct" : "trans")
            << "-guid=" << link->guid << "\">" << escape (link->text) << "</a>";
    }
    else
        out << escape (text (cell));
}

void
csv_cell (std::ostream& out, const Cell& cell)
{
    out << '"';
    for (auto c : text (cell))
    {
        if (c == '"')
            out << '"';
        out << c;
    }
    out << '"';
}

std::string
read_string (const json::value& value)
{
    const auto& s = value.as_string ();
    return {s.data (), s.size ()};
}
}

std::string
serialize (const Options& options)
{
    periods (options);
    json::array ends;
    for (const auto& date : options.ends)
        ends.emplace_back (date);
    json::object config {{"version", 2}, {"currency", options.currency}, {"price_source", options.price_source}, {"template_guid", lookup (options.report).guid},
                                         {"start", options.start}, {"ends", ends}, {"omit_zero", options.omit_zero}};
    if (options.stylesheet != "plain")
    {
        config["version"] = 3;
        config["stylesheet"] = options.stylesheet;
    }
    if (!options.account_guids.empty () || !options.title.empty () || options.start.find ("relative:") == 0 ||
        std::any_of (options.ends.begin (), options.ends.end (),
                     [] (const auto& end) { return end.find ("relative:") == 0; }))
    {
        config["version"] = 4;
        config["stylesheet"] = options.stylesheet;
        config["title"] = options.title;
        if (!options.account_guids.empty ())
            config["accounts"] = json::value_from (options.account_guids);
    }
    if (const auto& filters = options.transaction_filters)
    {
        config["version"] = 5;
        config["transaction_filters"] = json::object {{"reconcile", filters->reconcile},
                                                       {"voids", filters->voids}, {"closing", filters->closing}};
    }
    if (const auto& sort = options.transaction_sort)
    {
        auto encode = [](const SortKey& k) {
            return json::object {{"key", k.key}, {"order", k.order}, {"interval", k.interval},
                                 {"subtotal", k.subtotal}};
        };
        config["version"] = 6;
        config["grand_total"] = sort->grand_total;
        config["primary"] = encode (sort->primary);
        config["secondary"] = encode (sort->secondary);
    }
    return json::serialize (config);
}

Options
load_config (const std::string& filename)
{
    char* data = nullptr;
    gsize length = 0;
    if (!g_file_get_contents (filename.c_str (), &data, &length, nullptr))
        throw std::runtime_error ("Cannot read report configuration: " + filename);
    std::unique_ptr<char, decltype (&g_free)> contents {data, g_free};
    return deserialize ({contents.get (), length});
}

Options
deserialize (const std::string& input)
{
    auto parsed = json::parse (input);
    const auto& obj = parsed.as_object ();
    auto version = obj.at ("version").as_int64 ();
    if (!((version == 1 && obj.size () == 5) || (version == 2 && obj.size () == 7) ||
          (version == 3 && obj.size () == 8) || (version == 4 && obj.size () == (obj.contains ("accounts") ? 10u : 9u)) ||
          ((version == 5 || version == 6) && obj.size () == (version == 5 ? 11u : 14u) &&
           obj.contains ("accounts"))))
        throw std::invalid_argument ("Unsupported report configuration");
    Options options;
    if (version == 6)
    {
        auto decode = [](const json::value& value) {
            const auto& key = value.as_object ();
            if (key.size () != 4)
                throw std::invalid_argument ("Invalid sort settings");
            return SortKey {read_string (key.at ("key")), read_string (key.at ("order")),
                            read_string (key.at ("interval")), key.at ("subtotal").as_bool ()};
        };
        options.transaction_sort = TransactionSort {decode (obj.at ("primary")), decode (obj.at ("secondary")),
                                                     obj.at ("grand_total").as_bool ()};
    }
    if (version >= 5)
    {
        const auto& filters = obj.at ("transaction_filters").as_object ();
        if (filters.size () != 3)
            throw std::invalid_argument ("Invalid transaction filters");
        options.transaction_filters = TransactionFilters {read_string (filters.at ("reconcile")),
                                                          read_string (filters.at ("voids")),
                                                          read_string (filters.at ("closing"))};
    }
    if (version >= 4)
        options.title = read_string (obj.at ("title"));
    if (version >= 4 && obj.contains ("accounts"))
    {
        for (const auto& id : obj.at ("accounts").as_array ())
            options.account_guids.push_back (read_string (id));
        if (options.account_guids.empty ())
            throw std::invalid_argument ("Empty account selection");
    }
    if (version >= 3)
        options.stylesheet = read_string (obj.at ("stylesheet"));
    if (version >= 2)
    {
        options.currency = read_string (obj.at ("currency"));
        options.price_source = read_string (obj.at ("price_source"));
    }
    options.report = lookup (read_string (obj.at ("template_guid"))).name;
    options.start = read_string (obj.at ("start"));
    for (const auto& date : obj.at ("ends").as_array ())
        options.ends.push_back (read_string (date));
    options.omit_zero = obj.at ("omit_zero").as_bool ();
    periods (options);
    return options;
}

Report::Report (Options options)
    : m_options {std::move (options)}, m_definition {lookup (m_options.report)}
{
    periods (m_options);
}

void
Report::render (QofBook* book, const std::string& format, std::ostream& out) const
{
    if (!book)
        throw std::invalid_argument ("Missing report book");
    const auto& def = m_definition;
    auto dates = periods (m_options);
    bool html = format == "html", csv = format == "csv", json_output = format == "json";
    if (!html && !csv && !json_output && format != "text")
        throw std::invalid_argument ("Expected html, csv, json or text");
    if (html)
    {
        out << "<!doctype html><html><head><meta charset=\"utf-8\"><title>" << escape (title ())
            << "</title><style>body{font-family:sans-serif}table{border-collapse:collapse}"
               "th,td{padding:.35em .65em;border-bottom:1px solid #ccc}.number{text-align:right;"
               "font-variant-numeric:tabular-nums}tr{break-inside:avoid}";
        if (m_options.stylesheet == "compact")
            out << "body{font-size:10pt}th,td{padding:.1em .35em}h1{font-size:14pt}";
        else if (m_options.stylesheet == "ledger")
            out << "th{background:#214658;color:white}tr:nth-child(odd){background:#edf3f5}"
                   "td.number{white-space:nowrap}td.neg{color:#a12222}"
                   "@media print{th{background:white;color:black;border-bottom:2px solid black}}";
        out << "</style></head><body><h1>" << escape (title ()) << "</h1><table>\n";
    }
    if (json_output)
        out << "{\"template_guid\":\"" << def.guid << "\",\"columns\":";
    bool chart = html && def.chart != Chart::none;
    ChartWriter writer;
    std::ostringstream plots;
    bool header = true, first = true;
    size_t width = 0;
    def.generate (book, dates, m_options, [&](const Row& row)
    {
        if (header)
            width = row.size ();
        if (row.size () != width)
            throw std::logic_error ("Inconsistent report row width");
        if (chart)
            writer.append (row, header, plots, def.chart);
        if (html)
            out << "<tr>";
        if (json_output)
            out << (first ? "[" : ",[");
        for (size_t i = 0; i < row.size (); ++i)
        {
            const auto& cell = row[i];
            if (i && !html)
                out << (csv || json_output ? ',' : '\t');
            if (html)
            {
                if (header)
                    out << "<th>";
                else if (auto number = std::get_if<gnc_numeric> (&cell))
                    out << (m_options.stylesheet == "ledger" && gnc_numeric_negative_p (*number) ?
                            "<td class=\"number neg\">" : "<td class=\"number\">");
                else
                    out << "<td>";
                html_cell (out, cell);
                out << (header ? "</th>" : "</td>");
            }
            else if (json_output)
                out << json::serialize (json_cell (cell));
            else if (csv)
                csv_cell (out, cell);
            else
            {
                for (unsigned char c : text (cell))
                    out << (c < 32 || c == 127 ? ' ' : static_cast<char> (c));
            }
        }
        if (html)
            out << "</tr>";
        if (json_output)
            out << (header ? "],\"rows\":[" : "]");
        else
            out << (csv ? "\r\n" : "\n");
        first = header;
        header = false;
        if (!out)
            throw std::runtime_error ("Report output failed");
    });
    if (html)
    {
        out << "</table>\n";
        if (chart)
        {
            writer.flush (plots, def.chart);
            write_chart_library (out);
            out << plots.str ();
        }
        out << "</body></html>\n";
    }
    if (json_output)
        out << "]}\n";
    if (!out)
        throw std::runtime_error ("Report output failed");
}
}
