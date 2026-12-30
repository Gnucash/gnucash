/* SPDX-License-Identifier: GPL-2.0-or-later */
#include <config.h>

#include <glib/gi18n.h>

#include <algorithm>
#include <unordered_set>

#include "gnc-command-palette-links.hpp"

#include "SX-book.h"
#include "gnc-date.h"
#include "gnc-lot.h"
#include "gnc-ui-util.h"

namespace gnc::palette
{
namespace
{
std::string str (const char* s) { return s ? s : ""; }

std::string date (const Transaction* trans)
{
    char buffer[MAX_DATE_LENGTH + 1] = "";
    qof_print_date_buff (buffer, MAX_DATE_LENGTH, xaccTransRetDatePosted (trans));
    return buffer;
}

std::string amount (const Split* split)
{
    const auto pinfo{gnc_account_print_info (xaccSplitGetAccount (split), TRUE)};
    return str (xaccPrintAmount (xaccSplitGetAmount (split), pinfo));
}

std::string account_name (const Account* account)
{
    auto name = gnc_account_get_full_name (account);
    auto result = str (name);
    g_free (name);
    return result;
}

Target target (Target::Type type, const void* entity, std::string name, std::string detail = "")
{
    Target result{type};
    result.guid = *qof_instance_get_guid (entity);
    result.name = std::move (name);
    result.detail = std::move (detail);
    return result;
}

Target split_target (Split* split)
{
    return target (Target::Type::split, split, account_name (xaccSplitGetAccount (split)),
                   date (xaccSplitGetParent (split)) + "  " + amount (split));
}

Target invoice_target (GncInvoice* invoice)
{
    auto owner = const_cast<GncOwner*> (gncInvoiceGetOwner (invoice));
    return target (Target::Type::invoice, invoice, str (gncInvoiceGetID (invoice)),
                   str (gncOwnerGetName (owner)));
}

void add (Links& links, const char* word, std::vector<Target> targets)
{
    if (!targets.empty ())
        links.push_back ({word, std::move (targets)});
}

Target owner_target (const GncOwner* owner, Target::Type type)
{
    Target result{type};
    result.guid = *gncOwnerGetGUID (owner);
    result.owner_type = gncOwnerGetType (owner);
    result.name = str (gncOwnerGetName (owner));
    return result;
}

bool is_business_account (const Account* account)
{
    return xaccAccountIsAPARType (xaccAccountGetType (account));
}

/* The money side of each payment of an invoice. */
std::vector<Target> payments (GncInvoice* invoice)
{
    std::vector<Target> result;
    auto lot = gncInvoiceGetPostedLot (invoice);
    if (!lot)
        return result;
    std::unordered_set<Transaction*> seen;
    for (auto node = gnc_lot_get_split_list (lot); node; node = node->next)
    {
        auto trans = xaccSplitGetParent (GNC_SPLIT (node->data));
        if (xaccTransGetTxnType (trans) != TXN_TYPE_PAYMENT || !seen.insert (trans).second)
            continue;
        for (auto s = xaccTransGetSplitList (trans); s; s = s->next)
        {
            auto split = GNC_SPLIT (s->data);
            if (!is_business_account (xaccSplitGetAccount (split)))
                result.push_back (split_target (split));
        }
    }
    return result;
}

/* The invoices a transaction posts or pays. */
std::vector<GncInvoice*> invoices_of (Transaction* trans)
{
    if (auto invoice = gncInvoiceGetInvoiceFromTxn (trans))
        return {invoice};
    std::vector<GncInvoice*> result;
    std::unordered_set<GncInvoice*> seen;
    for (auto node = xaccTransGetSplitList (trans); node; node = node->next)
    {
        auto lot = xaccSplitGetLot (GNC_SPLIT (node->data));
        auto invoice = lot ? gncInvoiceGetInvoiceFromLot (lot) : nullptr;
        if (invoice && seen.insert (invoice).second)
            result.push_back (invoice);
    }
    return result;
}

SchedXaction* scheduled_origin (Transaction* trans)
{
    GncGUID* guid = nullptr;
    g_object_get (trans, "from-sched-xaction", &guid, nullptr);
    SchedXaction* result = nullptr;
    if (guid)
    {
        auto book = qof_instance_get_book (trans);
        for (auto node = gnc_book_get_schedxactions (book)->sx_list; node; node = node->next)
        {
            auto sx = static_cast<SchedXaction*> (node->data);
            if (guid_equal (qof_instance_get_guid (sx), guid))
                result = sx;
        }
        guid_free (guid);
    }
    return result;
}
}

Links transaction_links (Transaction* trans, Split* register_split)
{
    Links links;
    if (!trans)
        return links;

    std::vector<Target> invoices, paid;
    GncOwner owner;
    bool has_owner = false;
    for (auto invoice : invoices_of (trans))
    {
        invoices.push_back (invoice_target (invoice));
        for (auto& p : payments (invoice))
        {
            const auto same = [&](const Target& t) { return guid_equal (&t.guid, &p.guid); };
            if (std::none_of (paid.begin (), paid.end (), same))
                paid.push_back (p);
        }
        if (!has_owner)
        {
            gncOwnerCopy (gncOwnerGetEndOwner (const_cast<GncOwner*>
                          (gncInvoiceGetOwner (invoice))), &owner);
            has_owner = true;
        }
    }
    if (!has_owner)
    {
        GncOwner found;
        if (gncOwnerGetOwnerFromTxn (trans, &found))
        {
            gncOwnerCopy (gncOwnerGetEndOwner (&found), &owner);
            has_owner = true;
        }
    }
    /* On a payment's own row, "payment" would lead back here. */
    if (xaccTransGetTxnType (trans) == TXN_TYPE_PAYMENT)
        paid.clear ();

    std::vector<Target> others;
    for (auto node = xaccTransGetSplitList (trans); node; node = node->next)
    {
        auto split = GNC_SPLIT (node->data);
        if (split != register_split && xaccSplitGetAccount (split))
            others.push_back (split_target (split));
    }

    add (links, "invoice", invoices);
    add (links, "payment", paid);
    if (has_owner)
        add (links, "owner", {owner_target (&owner, Target::Type::owner)});
    add (links, "account", others);
    if (auto sx = scheduled_origin (trans))
    {
        add (links, "sx", {target (Target::Type::scheduled, sx,
                                   str (xaccSchedXactionGetName (sx)))});
    }
    if (auto uri = xaccTransGetDocLink (trans); uri && *uri)
    {
        Target link{Target::Type::uri};
        link.name = link.uri = uri;
        add (links, "link", {link});
    }
    return links;
}

Links invoice_links (GncInvoice* invoice, Account* line_account)
{
    Links links;
    if (!invoice)
        return links;
    add (links, "payment", payments (invoice));
    auto owner = gncOwnerGetEndOwner (const_cast<GncOwner*> (gncInvoiceGetOwner (invoice)));
    if (owner && gncOwnerGetName (owner))
        add (links, "owner", {owner_target (owner, Target::Type::owner)});
    if (auto posted = gncInvoiceGetPostedTxn (invoice))
    {
        std::vector<Target> targets;
        auto account = gncInvoiceGetPostedAcc (invoice);
        for (auto node = xaccTransGetSplitList (posted); node; node = node->next)
        {
            auto split = GNC_SPLIT (node->data);
            if (xaccSplitGetAccount (split) == account)
            {
                targets.push_back (split_target (split));
                break;
            }
        }
        add (links, "posting", targets);
    }
    if (line_account)
        add (links, "account", {target (Target::Type::account, line_account,
                                        account_name (line_account))});
    if (auto uri = gncInvoiceGetDocLink (invoice); uri && *uri)
    {
        Target link{Target::Type::uri};
        link.name = link.uri = uri;
        add (links, "link", {link});
    }
    return links;
}

Links account_links (Account* account)
{
    Links links;
    if (!account)
        return links;
    auto open = target (Target::Type::account, account, account_name (account));
    add (links, "register", {open});
    if (gnc_account_n_children (account) > 0)
    {
        open.subaccounts = true;
        add (links, "register tree", {open});
    }
    return links;
}

Links owner_links (const GncOwner* owner)
{
    Links links;
    if (!owner || !gncOwnerGetName (owner))
        return links;
    add (links, "documents", {owner_target (owner, Target::Type::owner)});
    add (links, "edit", {owner_target (owner, Target::Type::edit_owner)});
    return links;
}

Links scheduled_links (SchedXaction* sx)
{
    Links links;
    if (!sx)
        return links;
    add (links, "edit", {target (Target::Type::scheduled, sx,
                                 str (xaccSchedXactionGetName (sx)))});
    return links;
}
}
