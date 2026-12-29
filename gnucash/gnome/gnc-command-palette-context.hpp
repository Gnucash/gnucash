/* SPDX-License-Identifier: GPL-2.0-or-later */
/** @file gnc-command-palette-context.hpp
 *  @brief What the command palette can do from the current page.
 */
#ifndef GNC_COMMAND_PALETTE_CONTEXT_HPP
#define GNC_COMMAND_PALETTE_CONTEXT_HPP

#include "gnc-command-palette-links.hpp"
#include "gnc-main-window.h"

namespace gnc::palette
{
struct Context
{
    std::string title; /**< the selected object */
    Links links;
};

Context current_context (GncMainWindow* window);
}
#endif
