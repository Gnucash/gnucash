/* SPDX-License-Identifier: GPL-2.0-or-later */
#include <config.h>

#include <gtk/gtk.h>

#include "gnc-command-palette-context.hpp"

#include "gnc-ledger-display.h"
#include "gnc-plugin-page-account-tree.h"
#include "gnc-plugin-page-budget.h"
#include "gnc-plugin-page-invoice.h"
#include "gnc-plugin-page-owner-tree.h"
#include "gnc-plugin-page-register.h"
#include "gnc-plugin-page-sx-list.h"
#include "gnc-split-reg.h"
#include "split-register.h"

extern "C"
{
#include "dialog-invoice.h"
}

namespace gnc::palette
{
namespace
{
std::string str (const char* s) { return s ? s : ""; }

std::string full_name (const Account* account)
{
    if (!account)
        return "";
    auto name = gnc_account_get_full_name (account);
    auto result = str (name);
    g_free (name);
    return result;
}

Context register_context (GncPluginPage* page)
{
    auto gsr = gnc_plugin_page_register_get_gsr (page);
    if (!gsr)
        return {};
    auto reg = gnc_ledger_display_get_split_register (gsr->ledger);
    auto trans = gnc_split_register_get_current_trans (reg);
    auto split = gnc_split_register_get_current_split (reg);
    auto blank = gnc_split_register_get_blank_split (reg);
    /* The empty row at the bottom is not a transaction yet. */
    if (!trans || (blank && trans == xaccSplitGetParent (blank)))
        return {};
    return {str (xaccTransGetDescription (trans)), transaction_links (trans, split)};
}
}

Context current_context (GncMainWindow* window)
{
    auto page = gnc_main_window_get_current_page (window);
    if (!page)
        return {};
    if (GNC_IS_PLUGIN_PAGE_REGISTER (page))
        return register_context (page);
    if (GNC_IS_PLUGIN_PAGE_INVOICE (page))
    {
        auto iw = gnc_plugin_page_invoice_get_invoice_window (page);
        auto invoice = iw ? gnc_invoice_window_get_invoice (iw) : nullptr;
        if (!invoice)
            return {};
        return {str (gncInvoiceGetID (invoice)),
                invoice_links (invoice, gnc_invoice_window_get_entry_account (iw))};
    }
    if (GNC_IS_PLUGIN_PAGE_ACCOUNT_TREE (page))
    {
        auto account = gnc_plugin_page_account_tree_get_current_account
                       (GNC_PLUGIN_PAGE_ACCOUNT_TREE (page));
        return {full_name (account), account_links (account)};
    }
    if (GNC_IS_PLUGIN_PAGE_BUDGET (page))
    {
        auto account = gnc_plugin_page_budget_get_current_account (page);
        return {full_name (account), account_links (account)};
    }
    if (GNC_IS_PLUGIN_PAGE_OWNER_TREE (page))
    {
        auto owner = gnc_plugin_page_owner_tree_get_current_owner
                     (GNC_PLUGIN_PAGE_OWNER_TREE (page));
        return {owner ? str (gncOwnerGetName (owner)) : "", owner_links (owner)};
    }
    if (GNC_IS_PLUGIN_PAGE_SX_LIST (page))
    {
        auto sx = gnc_plugin_page_sx_list_get_current (page);
        if (!sx)
            return {};
        auto links = scheduled_links (sx);
        return {links.front ().targets.front ().name, links};
    }
    return {};
}
}
