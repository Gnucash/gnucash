// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <gtk/gtk.h>
#include "gnc-component-manager.h"
#include "gnc-gnome-utils.h"

static int stage;

static void
status_changed (gboolean running)
{
    g_assert_true (gnucash_ui_is_running ());
    g_assert_cmpint (stage, ==, running ? 0 : 2);
    ++stage;
}

static gboolean
quit_loop (gpointer unused)
{
    g_assert_cmpint (stage, ==, 1);
    ++stage;
    gtk_main_quit ();
    return G_SOURCE_REMOVE;
}

int
main (void)
{
    // No widgets or display needed. The idle callback exits the real GTK loop.
    gnc_gnome_utils_init_with_callbacks (status_changed, NULL);
    g_idle_add (quit_loop, NULL);
    int result = gnc_ui_start_event_loop ();
    g_assert_cmpint (stage, ==, 3);
    g_assert_false (gnucash_ui_is_running ());
    gnc_component_manager_shutdown ();
    return result;
}
