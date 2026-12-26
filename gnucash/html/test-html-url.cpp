// SPDX-License-Identifier: GPL-2.0-or-later
#include <gtk/gtk.h>
#include "gnc-html.h"

static void
check_url (URLType type, const char* location, const char* label, const char* expected)
{
    auto url = gnc_build_url (type, location, label);
    g_assert_cmpstr (url, ==, expected);
    g_free (url);
}

int main ()
{
    // No Guile boot, module load, HTML widget or explicit initialization.
    check_url (URL_TYPE_REGISTER, "acct-guid=abc", nullptr, "gnc-register:acct-guid=abc");
    check_url (URL_TYPE_REPORT, "id=17", "", "gnc-report:id=17#");
    check_url (URL_TYPE_JUMP, nullptr, "total", "#total");
    g_assert_true (gnc_html_register_urltype ("custom", "gnc-custom"));
    gnc_html_initialize ();
    g_assert_false (gnc_html_register_urltype ("REGISTER", "different"));
    check_url ("CUSTOM", "key", "anchor", "gnc-custom:key#anchor");
    check_url (URL_TYPE_REGISTER, "trans-guid=xyz", "", "gnc-register:trans-guid=xyz#");
    return 0;
}
