/* SPDX-License-Identifier: GPL-2.0-or-later */
/** @file gnc-command-palette-links.hpp
 *  @brief Where the command palette can jump from an engine object.
 *  Engine only, no GTK, so it can be unit tested.
 */
#ifndef GNC_COMMAND_PALETTE_LINKS_HPP
#define GNC_COMMAND_PALETTE_LINKS_HPP

#include <string>
#include <vector>

#include "Account.h"
#include "SchedXaction.h"
#include "Split.h"
#include "Transaction.h"
#include "gncInvoice.h"
#include "gncOwner.h"

namespace gnc::palette
{
struct Target
{
    enum class Type { account, split, invoice, owner, edit_owner, scheduled, uri };
    Type type;
    GncGUID guid{};              /**< account, split, invoice, owner or SX */
    GncOwnerType owner_type = GNC_OWNER_NONE;
    bool subaccounts = false;
    std::string name;            /**< shown to the user */
    std::string detail;
    std::string uri;
};

struct Link
{
    std::string word;            /**< "invoice", "payment", … */
    std::vector<Target> targets; /**< never empty */
};
using Links = std::vector<Link>;

/** From a register row. register_split may be NULL. */
Links transaction_links (Transaction* trans, Split* register_split);

/** From an invoice, bill or voucher; line_account may be NULL. */
Links invoice_links (GncInvoice* invoice, Account* line_account);

Links account_links (Account* account);
Links owner_links (const GncOwner* owner);
Links scheduled_links (SchedXaction* sx);
}
#endif
