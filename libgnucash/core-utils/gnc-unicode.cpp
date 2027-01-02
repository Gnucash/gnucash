/********************************************************************
 * gnc-icu-locale.cpp -- Localization with ICU.                        *
 *                                                                  *
 * Copyright (C) 2025 John Ralls <jralls@ceridwen.us                *
 *                                                                  *
 * This program is free software; you can redistribute it and/or    *
 * modify it under the terms of the GNU General Public License as   *
 * published by the Free Software Foundation; either version 2 of   *
 * the License, or (at your option) any later version.              *
 *                                                                  *
 * This program is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY; without even the implied warranty of   *
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the    *
 * GNU General Public License for more details.                     *
 *                                                                  *
 * You should have received a copy of the GNU General Public License*
 * along with this program; if not, contact:                        *
 *                                                                  *
 * Free Software Foundation           Voice:  +1-617-542-5942       *
 * 51 Franklin Street, Fifth Floor    Fax:    +1-617-542-2652       *
 * Boston, MA  02110-1301,  USA       gnu@gnu.org                   *
 ********************************************************************/

#include "gnc-unicode.h"

#include <memory>
#include <unicode/stsearch.h>
#include <unicode/tblcoll.h>
#include <unicode/coll.h>
#include "gnc-locale-utils.h"
#include <glib-2.0/glib.h>

constexpr const char *logdomain{"gnc.locale"};

static const icu::Locale&
compare_locale()
{
    static const icu::Locale locale = []
    {
        std::unique_ptr<gchar, decltype(&g_free)> name{gnc_locale_name(), g_free};
        return icu::Locale{name.get()};
    }();
    return locale;
}

static std::unique_ptr<icu::RuleBasedCollator>
make_collator(icu::Collator::ECollationStrength strength)
{
    UErrorCode status{U_ZERO_ERROR};
    std::unique_ptr<icu::Collator> coll{
        icu::Collator::createInstance(compare_locale(), status)};
    auto* rules = dynamic_cast<icu::RuleBasedCollator*>(coll.get());
    if (U_FAILURE(status) || !rules)
    {
        g_log(logdomain, G_LOG_LEVEL_ERROR,
              "Failed to create collator for locale %s: %s",
              compare_locale().getName(),
              U_FAILURE(status) ? u_errorName(status) : "Expected a RuleBasedCollator");
        return nullptr;
    }
    rules->setStrength(strength);
    coll.release();
    return std::unique_ptr<icu::RuleBasedCollator>{rules};
}

static bool
unicode_has_substring_internal(icu::RuleBasedCollator* coll,
                               const char* needle, const char* haystack,
                               int* position, int* length)
{
    if (!coll)
        return false;

    UErrorCode status{U_ZERO_ERROR};
    auto u_needle{icu::UnicodeString::fromUTF8(needle)};
    auto u_haystack{icu::UnicodeString::fromUTF8(haystack)};
    icu::StringSearch search(u_needle, u_haystack, coll, nullptr, status);

    if (U_FAILURE(status))
    {
        g_log(logdomain, G_LOG_LEVEL_ERROR,
              "StringSearch creation failed for %s", haystack);
        return false;
    }

    auto pos{search.first(status)};
    if (U_FAILURE(status))
    {
        g_log(logdomain, G_LOG_LEVEL_ERROR,
              "StringSearch encountered an error finding %s in %s",
              needle, haystack);
        return false;
    }
    if (pos == USEARCH_DONE)
    {
        g_log(logdomain, G_LOG_LEVEL_DEBUG, "%s not found in %s",
              needle, haystack);
        return false;
    }

    if (position && length)
    {
        *position = pos;
        *length = search.getMatchedLength();
    }

    g_log(logdomain, G_LOG_LEVEL_DEBUG, "%s found in %s at index %d",
          needle, haystack, pos);
    return true;
}

bool
gnc_unicode_has_substring_base_chars(const char* needle,
                                     const char* haystack,
                                     int* position,
                                     int* length)
{
    static const auto coll{make_collator(icu::Collator::PRIMARY)};
    return unicode_has_substring_internal(coll.get(), needle, haystack, position, length);
}

bool
gnc_unicode_has_substring_accented_chars(const char* needle,
                                         const char* haystack,
                                         int* position,
                                         int* length)
{
    static const auto coll{make_collator(icu::Collator::SECONDARY)};
    return unicode_has_substring_internal(coll.get(), needle, haystack, position, length);
}

bool
gnc_unicode_has_substring_accented_case_sensitive(const char* needle,
                                                  const char* haystack,
                                                  int* position,
                                                  int* length)
{
    static const auto coll{make_collator(icu::Collator::TERTIARY)};
    return unicode_has_substring_internal(coll.get(), needle, haystack, position, length);
}

bool
gnc_unicode_has_substring_identical(const char* needle,
                                    const char*haystack,
                                    int* position,
                                    int* length)
{
    auto location = strstr(haystack, needle);
    if (location && location != haystack)
    {
        *position = static_cast<int>(location - haystack);
        *length = strlen(needle);
        return true;
    }
    return false;
}

static int
unicode_compare_internal(const icu::RuleBasedCollator* coll,
                         const char* one, const char* two)
{
    if (!coll)
        return -99;

    UErrorCode status{U_ZERO_ERROR};
    auto result{coll->compareUTF8(one, two, status)};
    if (U_FAILURE(status))
    {
        g_log(logdomain, G_LOG_LEVEL_ERROR,
              "Comparison of %s and %s in locale %s failed: %s",
              one, two, compare_locale().getName(), u_errorName(status));
        return -99;
    }

    return result;
}

int
gnc_unicode_compare_base_chars(const char* one, const char* two)
{
    static const auto coll{make_collator(icu::Collator::PRIMARY)};
    return unicode_compare_internal(coll.get(), one, two);
}

int
gnc_unicode_compare_accented_chars(const char* one, const char* two)
{
    static const auto coll{make_collator(icu::Collator::SECONDARY)};
    return unicode_compare_internal(coll.get(), one, two);
}

int
gnc_unicode_compare_accented_case_sensitive(const char* one, const char* two)
{
    static const auto coll{make_collator(icu::Collator::TERTIARY)};
    return unicode_compare_internal(coll.get(), one, two);
}

int
gnc_unicode_compare_identical(const char* one, const char* two)
{
    static const auto coll{make_collator(icu::Collator::IDENTICAL)};
    return unicode_compare_internal(coll.get(), one, two);

}
