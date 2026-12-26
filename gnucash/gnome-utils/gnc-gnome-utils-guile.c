// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <libguile.h>
#include "gnc-gnome-utils.h"
#include "gnc-menu-extensions.h"

extern SCM scm_init_sw_gnome_utils_module (void);

static void
set_ui_status (gboolean running)
{
    scm_call_1 (scm_c_public_ref ("gnucash gnome-utils", "gnc:set-ui-status"), scm_from_bool (running));
}

void
gnc_gnome_utils_init (void)
{
    gnc_gnome_utils_init_with_callbacks (set_ui_status, gnc_extensions_shutdown);
    scm_init_sw_gnome_utils_module ();
    scm_c_use_module ("sw_gnome_utils");
    scm_c_use_module ("gnucash gnome-utils");
}
