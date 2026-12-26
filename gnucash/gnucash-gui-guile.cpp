// SPDX-License-Identifier: GPL-2.0-or-later
#include <config.h>
#include <libguile.h>
#include <guile-mappings.h>
#include "gnucash-commands.hpp"

namespace
{
void
run_with_guile (void* data, int, char**)
{
    scm_c_eval_string ("(debug-set! stack 200000)");
    scm_set_current_module (scm_c_resolve_module ("gnucash utilities"));
    scm_c_use_module ("gnucash app-utils");
    (*static_cast<std::function<void ()>*> (data)) ();
}
}

void
Gnucash::boot_gui (int argc, char** argv, std::function<void ()> run)
{
    // Guile owns the main thread's stack for the lifetime of the GTK loop.
    scm_boot_guile (argc, argv, run_with_guile, &run);
}
