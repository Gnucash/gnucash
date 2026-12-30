/* SPDX-License-Identifier: GPL-2.0-or-later */
/** @file gnc-command-palette.h
 *  @brief A Spotlight-like prompt to open accounts, business documents,
 *  owners and transaction searches from the keyboard.
 */
#ifndef GNC_COMMAND_PALETTE_H
#define GNC_COMMAND_PALETTE_H

#include <gtk/gtk.h>

#ifdef __cplusplus
extern "C" {
#endif

/** Show the palette over a GncMainWindow. */
void gnc_command_palette_show (GtkWindow *window);

#ifdef __cplusplus
}
#endif
#endif
