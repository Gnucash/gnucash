// SPDX-License-Identifier: GPL-2.0-or-later
// Civil dates. A period is an inclusive pair of local time64 boundaries.
#include "book.hpp"

#include <algorithm>
#include <array>
#include <cmath>

namespace gnc::shell::book
{
namespace
{
struct Civil
{
    int y, m, d, wday;
};

Civil parts (time64 t)
{
    struct tm tm{};
    gnc_localtime_r (&t, &tm);
    return {tm.tm_year + 1900, tm.tm_mon + 1, tm.tm_mday, tm.tm_wday};
}

bool same_day (time64 t, int y, int m, int d)
{
    const auto p = parts (t);
    return p.y == y && p.m == m && p.d == d;
}

int days (int y, int m)
{
    if (m == 2)
        return y % 4 == 0 && (y % 100 != 0 || y % 400 == 0) ? 29 : 28;
    return m == 4 || m == 6 || m == 9 || m == 11 ? 30 : 31;
}

int floor_div (int a, int b) { return a / b - (a % b && (a % b < 0) != (b < 0)); }

time64 civil (int y, int m, int d)
{
    if (!(y >= 1400 && y <= 9999 && m >= 1 && m <= 12 && d >= 1 && d <= days (y, m)))
        throw ShellError{"Invalid calendar date: " + std::to_string (y) + "-"
                         + std::to_string (m) + "-" + std::to_string (d)};
    const time64 t = gnc_dmy2time64 (d, m, y);
    // Some historical zone rules disagree at New Year (Perth 2006).
    // Locate the actual first local second if midnight did not round-trip.
    if (same_day (t, y, m, d) && !same_day (t - 1, y, m, d))
        return t;
    time64 lo = t - 43200, hi = t + 43200;
    while (true)
    {
        const time64 mid = lo + (hi - lo) / 2;
        if (mid == lo)
        {
            if (!same_day (hi, y, m, d))
                throw ShellError{"Date outside the local calendar."};
            return hi;
        }
        (same_day (mid, y, m, d) ? hi : lo) = mid;
    }
}

time64 shift_month (time64 t, int n)
{
    const auto p = parts (t);
    const int i = p.y * 12 + p.m - 1 + n;
    const int year = floor_div (i, 12), month = i - year * 12 + 1;
    return civil (year, month, std::min (p.d, days (year, month)));
}

Period bounds (time64 a, time64 b)
{
    if (a > b)
        throw ShellError{"The start date is after the end date."};
    return {gnc_time64_get_day_start (a), gnc_time64_get_day_end (b)};
}

time64 calendar_start (Unit unit, time64 t)
{
    const auto p = parts (t);
    switch (unit)
    {
    case Unit::week: return shift_day (t, -((p.wday + 6) % 7));
    case Unit::month: return civil (p.y, p.m, 1);
    case Unit::quarter: return civil (p.y, p.m - (p.m - 1) % 3, 1);
    case Unit::year: return civil (p.y, 1, 1);
    case Unit::day: break;
    }
    return gnc_time64_get_day_start (t);
}

int months_in (Unit unit)
{
    return unit == Unit::month ? 1 : unit == Unit::quarter ? 3 : 12;
}

int round_days (time64 seconds)
{
    return static_cast<int> (std::llround (seconds / 86400.0));
}
}

std::string DateSpec::repr () const
{
    static const char* units[] = {"day", "week", "month", "quarter", "year"};
    auto date = [](int y, int m, int d)
    {
        return "(" + std::to_string (y) + " " + std::to_string (m) + " " + std::to_string (d) + ")";
    };
    const std::string u = units[static_cast<int> (unit)];
    switch (type)
    {
    case Type::none: return "#f";
    case Type::all: return "all";
    case Type::today: return "(today)";
    case Type::yesterday: return "(yesterday)";
    case Type::span:
        return "(span " + date (y, m, d)
            + (end ? " " + date ((*end)[0], (*end)[1], (*end)[2]) : "") + ")";
    case Type::calendar: return "(calendar " + u + ")";
    case Type::month: return "(month " + std::to_string (y) + " " + std::to_string (m) + ")";
    case Type::this_: return "(this " + u + ")";
    case Type::last: return "(last " + std::to_string (n) + " " + u + ")";
    case Type::automatic: return "auto";
    case Type::latest: return "latest";
    case Type::inherit: return "inherit";
    case Type::step: return "(step " + std::to_string (n) + ")";
    case Type::skip: return "(skip " + std::to_string (n) + ")";
    }
    return {};
}

std::string shell_date (time64 t)
{
    std::unique_ptr<char, decltype (&g_free)> s{gnc_print_time64 (t, "%Y-%m-%d"), &g_free};
    return s ? s.get () : "";
}

std::string shell_range (const Period& p)
{
    return shell_date (p.first) + " through " + shell_date (p.last);
}

// Start from local noon so a DST boundary does not shift the calendar day.
time64 shift_day (time64 t, int n)
{
    return gnc_time64_get_day_start (gnc_time64_get_day_start (t) + 43200
                                     + static_cast<time64> (n) * 86400);
}

// Preserve the original stride across repeated steps, even if a 28-day
// window happens to land on the whole of February.
Period adjacent_period (const Period& p, int direction, const Period& original,
                        std::optional<time64> target)
{
    const time64 a = original.first, b = original.last + 1;
    const auto first = parts (a), after = parts (b);
    const bool monthly = first.d == 1 && after.d == 1;
    const int width = monthly ? 12 * (after.y - first.y) + after.m - first.m
        : round_days (b - a);
    const auto shift = monthly ? shift_month : shift_day;
    // Skip directly to the matching period, even across years of
    // inactivity. Count calendar months or local days, never seconds.
    const time64 base = p.first;
    int stride = width * direction;
    if (target)
    {
        const auto from = parts (base), to = parts (*target);
        const int distance = monthly ? 12 * (to.y - from.y) + to.m - from.m
            : round_days (gnc_time64_get_day_start (*target) - base);
        stride = width * floor_div (distance, width);
    }
    return {shift (base, stride), shift (base, stride + width) - 1};
}

Period calendar_period (Unit unit, time64 t)
{
    const time64 start = calendar_start (unit, t);
    const time64 next = unit == Unit::week ? shift_day (start, 7)
        : shift_month (start, months_in (unit));
    return {start, next - 1};
}

OptPeriod shell_period (const DateSpec& spec, time64 now)
{
    using Type = DateSpec::Type;
    const time64 today = gnc_time64_get_day_start (now);
    switch (spec.type)
    {
    case Type::today: return bounds (today, today);
    case Type::yesterday:
    {
        const time64 t = shift_day (today, -1);
        return bounds (t, t);
    }
    case Type::span:
    {
        const time64 a = civil (spec.y, spec.m, spec.d);
        return bounds (a, spec.end ? civil ((*spec.end)[0], (*spec.end)[1], (*spec.end)[2])
                                   : today);
    }
    case Type::calendar: return calendar_period (spec.unit, now);
    case Type::month:
        return calendar_period (Unit::month, civil (spec.y, spec.m, 1));
    case Type::this_: return bounds (calendar_start (spec.unit, now), today);
    case Type::last:
    {
        if (spec.unit == Unit::day)
            return bounds (shift_day (today, 1 - spec.n), today);
        const time64 t = calendar_start (spec.unit, now);
        return Period{spec.unit == Unit::week ? shift_day (t, -7 * spec.n)
                      : shift_month (t, -spec.n * months_in (spec.unit)), t - 1};
    }
    default: return {};
    }
}

// Ordinary steps and explicit ranges never request the index.
DateWindowRef listing_window (const DateSpec& spec, const DateWindowRef& previous,
                              const Activity& activity)
{
    using Type = DateSpec::Type;
    auto window = [](const OptPeriod& p) -> DateWindowRef
    {
        return p ? std::make_shared<const DateWindow> (DateWindow{*p, *p}) : nullptr;
    };
    switch (spec.type)
    {
    case Type::automatic:
    case Type::latest:
    case Type::inherit:
    {
        const auto& dates = activity ();
        return window (calendar_period (Unit::month,
                                        dates.empty () ? gnc_time (nullptr) : dates.back ()));
    }
    case Type::step:
    case Type::skip:
    {
        if (!previous)
            throw ShellError{"Choose a date period first."};
        const auto [p, anchor] = *previous;
        std::optional<time64> target;
        if (spec.type == Type::skip)
        {
            const auto& dates = activity ();
            auto it = spec.n > 0
                ? std::lower_bound (dates.begin (), dates.end (), p.last + 1)
                : std::lower_bound (dates.begin (), dates.end (), p.first);
            if (spec.n > 0 ? it == dates.end () : it == dates.begin ())
                throw ShellError{"No more activity in that direction."};
            target = spec.n > 0 ? *it : *(it - 1);
        }
        return std::make_shared<const DateWindow> (
            DateWindow{adjacent_period (p, spec.n, anchor, target), anchor});
    }
    default: return window (shell_period (spec));
    }
}

// Keep one listing's distinct timestamps per read-only session. The day
// matters for outstanding balances, due dates and owner activity.
const std::vector<time64>&
ActivityIndex::get (const Item* source, const std::string& filters, time64 today,
                    const std::function<void (const Visit&)>& scan)
{
    if (!(m_dates && m_room == source && m_plan == filters && m_day == today))
    {
        std::vector<time64> dates;
        scan ([&](time64 t) { dates.push_back (t); });
        std::sort (dates.begin (), dates.end ());
        dates.erase (std::unique (dates.begin (), dates.end ()), dates.end ());
        m_dates = std::move (dates);
        m_room = source;
        m_plan = filters;
        m_day = today;
    }
    return *m_dates;
}
}
