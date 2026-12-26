// SPDX-License-Identifier: GPL-2.0-or-later
// Object views, their narratives and the application the shell runs.
#include "book.hpp"

#include <algorithm>
#include <cstring>

#include "gnc-session.h"
#include "gnc-ui-util.h"
#include "guid.h"
#include "qof.h"

namespace gnc::shell::book
{
namespace
{
std::string guid_key (const void* instance)
{
    char buffer[GUID_ENCODING_LENGTH + 1];
    guid_to_string_buff (qof_instance_get_guid (instance), buffer);
    return buffer;
}

std::string entity (std::string_view text) { return style (Role::entity, text); }

std::string sentence_end (std::string text)
{
    text.erase (text.find_last_not_of ('.') + 1);
    return text;
}

// Register and payment rows identify one split. A grouped transaction
// can only identify the source account, which may occur more than once.
Split* origin_split (const Frame* parent)
{
    if (!parent || !parent->selection)
        return nullptr;
    const auto& r = as_row (*parent->selection->second);
    return r.kind == Kind::split || r.kind == Kind::payment ? r.split : nullptr;
}

Account* source_account (const Frame* parent)
{
    if (!parent)
        return nullptr;
    const auto& r = as_row (*parent->room);
    return r.kind == Kind::account ? r.account : nullptr;
}

FramePtr transaction_frame (const Ref& room, const Frame* parent)
{
    auto splits = to_vector<Split> (xaccTransGetSplitList (as_row (*room).trans));
    std::stable_sort (splits.begin (), splits.end (),
                      [](auto a, auto b) { return xaccSplitOrder (a, b) < 0; });
    Refs items;
    for (auto s : splits)
        items.push_back (split_row (s));
    auto selected = origin_split (parent);
    auto account = selected ? nullptr : source_account (parent);
    std::function<bool (Split*)> origin = [selected, account](Split* s)
    {
        return selected ? s == selected : account && xaccSplitGetAccount (s) == account;
    };
    Render render = [items, origin]
    {
        if (screen_capable ())
            say (style (Role::heading, "Splits"));
        numbered (items, 1, "", origin);
    };
    Open open = [](const Ref& r) -> Ref
    {
        return account_row (xaccSplitGetAccount (as_row (*r).split));
    };
    return make_frame (room, items, render, open);
}

Ref open_document_line (const Ref& r)
{
    const auto& row = as_row (*r);
    if (row.kind != Kind::entry)
        return open_payment (r);
    if (!row.account)
        throw ShellError{"No assigned account."};
    return account_row (row.account);
}

void line_details (const Row& r, size_t n)
{
    const auto action = clean (gncEntryGetAction (r.entry));
    const auto notes = clean (gncEntryGetNotes (r.entry));
    if (action.empty () && notes.empty ())
        return;
    say ("  [" + std::to_string (n) + "]" + (action.empty () ? "" : "  Action: " + action)
         + (notes.empty () ? "" : "  Notes: " + notes));
}

FramePtr document_frame (const Ref& room)
{
    auto doc = as_row (*room).invoice;
    Refs entries;
    for (const auto& line : doc_lines (doc))
        entries.push_back (line);
    const auto settlement = doc_settlement (doc);
    Refs payments;
    if (settlement)
        for (const auto& r : settlement->allocations)
            payments.push_back (split_row (r->split, allocation_label (r->allocation) + "  "));
    Render render = [doc, entries, settlement, payments]
    {
        const auto edge = numbered (entries, 1, "No entries.");
        const Total total = [edge](const std::string& label, const std::string& text)
        {
            render_footer (edge, label, {text});
        };
        total ("Total", money (gncInvoiceGetCurrency (doc), gncInvoiceGetTotal (doc)));
        for (size_t i = 0; i < entries.size (); ++i)
            line_details (as_row (*entries[i]), i + 1);
        if (settlement)
        {
            render_settlement (*settlement, total);
            if (!payments.empty ())
            {
                say (style (Role::heading, "Payment splits and allocations"));
                numbered (payments, 1 + static_cast<int> (entries.size ()));
            }
        }
        else
        {
            total ("Outstanding", gncInvoiceIsPosted (doc) ? "Unknown" : "Unposted");
            if (gncInvoiceIsPosted (doc))
                say ("No posted lot available through today.");
        }
    };
    Refs rows = entries;
    rows.insert (rows.end (), payments.begin (), payments.end ());
    return make_frame (room, rows, render, open_document_line);
}

// Resolve destinations only when followed. A transaction may link to
// several documents of the same kind.
std::vector<Link> document_links (GncInvoice* doc)
{
    auto owner = gncInvoiceGetOwner (doc);
    std::vector<Link> links{{owner_kind (owner), "Open owner",
                             [owner]() -> std::variant<Ref, Choice> { return Ref{owner_row (owner)}; }}};
    if (gncInvoiceIsPosted (doc))
        links.push_back ({"posting", "Posting transaction",
                          [doc]() -> std::variant<Ref, Choice> { return Ref{posting_row (doc)}; }});
    return links;
}

std::vector<Link> transaction_links (Transaction* tx)
{
    const auto docs = linked_documents (tx);
    std::vector<std::string> kinds;
    for (auto d : docs)
    {
        const auto kind = doc_kind (d);
        if (std::find (kinds.begin (), kinds.end (), kind) == kinds.end ())
            kinds.push_back (kind);
    }
    std::vector<Link> links;
    for (const auto& kind : kinds)
        links.push_back ({kind, "Linked document", [docs, kind]() -> std::variant<Ref, Choice>
        {
            Choice choice{"document", {}, "Which document would you like to examine?"};
            for (auto d : docs)
                if (doc_kind (d) == kind)
                    choice.rooms.push_back (doc_row (d));
            return choice;
        }});
    return links;
}

// ---------------------------------------------------------------- Narratives
// Describe a focus without changing selection, history or query scope.

void account_introduction (Account* a)
{
    auto c = xaccAccountGetCommodity (a);
    const auto path = entity (account_path (a));
    if (!c)
    {
        say (fill (_("You are in ~a."), {path}));
        return;
    }
    const std::string mnemonic = gnc_commodity_get_mnemonic (c);
    if (xaccAccountGetPlaceholder (a))
    {
        say (fill (_("You are in ~a, a placeholder account in ~a."), {path, mnemonic}));
        return;
    }
    const char* message;
    switch (xaccAccountGetType (a))
    {
    case ACCT_TYPE_EXPENSE: message = _("You are in ~a, an expense account in ~a."); break;
    case ACCT_TYPE_INCOME: message = _("You are in ~a, an income account in ~a."); break;
    case ACCT_TYPE_BANK: message = _("You are in ~a, a bank account in ~a."); break;
    case ACCT_TYPE_CREDIT: message = _("You are in ~a, a credit card account in ~a."); break;
    case ACCT_TYPE_ASSET: message = _("You are in ~a, an asset account in ~a."); break;
    case ACCT_TYPE_LIABILITY: message = _("You are in ~a, a liability account in ~a."); break;
    default: message = _("You are in ~a. Its commodity is ~a.");
    }
    say (fill (message, {path, mnemonic}));
}

// Do not sum descendants or infer cash receipts from accrual postings.
void describe_position (Account* a, const gnc_commodity* c)
{
    const auto type = xaccAccountGetType (a);
    if (type == ACCT_TYPE_INCOME || type == ACCT_TYPE_EXPENSE)
    {
        DateSpec spec;
        spec.type = DateSpec::Type::this_;
        spec.unit = Unit::year;
        const auto range = *shell_period (spec);
        const auto net = xaccAccountGetNoclosingBalanceChangeForPeriod (
            a, range.first - 1, range.last, FALSE);
        if (type == ACCT_TYPE_INCOME)
            say (fill (_("Net income recorded here this year is ~a."),
                       {money (c, gnc_numeric_neg (net))}));
        else
            say (fill (_("Net expenses recorded here this year are ~a."), {money (c, net)}));
        return;
    }
    const auto balance = xaccAccountGetPresentBalance (a);
    const auto negated = gnc_numeric_neg (balance);
    switch (type)
    {
    case ACCT_TYPE_CREDIT:
    case ACCT_TYPE_LIABILITY:
    case ACCT_TYPE_PAYABLE:
        if (gnc_numeric_positive_p (balance))
            say (fill (_("This account has a debit balance of ~a."), {money (c, balance)}));
        else
            say (fill (_("The outstanding balance here is ~a."), {money (c, negated)}));
        break;
    case ACCT_TYPE_STOCK:
    case ACCT_TYPE_MUTUAL:
        say (fill (_("The current holding is ~a."), {money (c, balance)}));
        break;
    case ACCT_TYPE_EQUITY:
        say (fill (_("The equity balance here is ~a."), {money (c, negated)}));
        break;
    default:
        say (fill (_("The current balance here is ~a."), {money (c, balance)}));
    }
}

void describe_account (Account* a, const std::string& mode)
{
    if (mode != "brief")
        account_introduction (a);
    if (mode != "full")
        return;
    if (xaccAccountGetSplitsSize (a) == 0)
        say (_("There are no postings directly in this account."));
    else if (auto c = xaccAccountGetCommodity (a))
        describe_position (a, c);
}

void describe_link (const std::string& label, const std::string& uri)
{
    if (!uri.empty ())
        say (label + "  " + entity (uri));
}

void describe_transaction_links (Transaction* tx, bool narrate)
{
    for (auto d : linked_documents (tx))
    {
        const auto shortcut = style (Role::shortcut, "[" + doc_kind (d) + "]");
        const auto label = entity (doc_label (d));
        const auto owner = owner_label (gncInvoiceGetOwner (d));
        if (narrate)
            say (fill (_("This transaction is linked to ~a for ~a. ~a"),
                       {label, sentence_end (owner), shortcut}));
        else
            say (shortcut + " " + label + "  " + owner);
        describe_link (fill (_("  ~a link"), {doc_label (d)}), clean (gncInvoiceGetDocLink (d)));
    }
    describe_link (_("Transaction document link"), transaction_link (tx));
}

// Scrub.cpp names balancing accounts using the commodity mnemonic.
// A book created in English may be opened under a different locale.
std::optional<std::string> imbalance_account_name (const Split* split)
{
    auto account = xaccSplitGetAccount (split);
    const std::string name = xaccAccountGetName (account);
    const std::string localised = _("Imbalance");
    auto commodity = xaccAccountGetCommodity (account);
    if (!commodity || (name.rfind ("Imbalance-", 0) != 0 && name.rfind (localised, 0) != 0))
        return {};
    const auto suffix = std::string{"-"} + gnc_commodity_get_mnemonic (commodity);
    if (name != localised + suffix && name != "Imbalance" + suffix)
        return {};
    return name;
}

void optional_text (const char* message, const char* value)
{
    const auto text = clean (value);
    if (!text.empty ())
        say (fill (message, {text}));
}

void describe_transaction (Transaction* tx, const std::string& mode, const Item* source)
{
    if (mode != "brief")
    {
        const auto text = clean (xaccTransGetDescription (tx));
        const auto date = shell_date (xaccTransGetDate (tx));
        if (text.empty ())
            say (fill (_("You are examining an untitled transaction posted on ~a."), {date}));
        else
            say (fill (_("You are examining the transaction \"~a\", posted on ~a."),
                       {text, date}));
        describe_transaction_links (tx, true);
        if (source)
            say (fill (_("You came here from ~a."),
                       {entity (sentence_end (focus_title (as_row (*source))))}));
    }
    if (mode == "where")
        return;
    optional_text (_("Number: ~a"), xaccTransGetNum (tx));
    optional_text (_("Notes: ~a"), xaccTransGetNotes (tx));
    if (mode == "full")
        if (auto c = xaccTransGetCurrency (tx))
            say (fill (_("The transaction currency is ~a."), {gnc_commodity_get_mnemonic (c)}));
    if (xaccTransGetVoidStatus (tx))
        say (style (Role::warning, _("This transaction is void.")));
    else if (!xaccTransIsBalanced (tx))
        say (style (Role::warning, _("This transaction is unbalanced.")));
    else
        for (auto s : to_vector<Split> (xaccTransGetSplitList (tx)))
            if (auto name = imbalance_account_name (s))
            {
                say (style (Role::warning, fill (_("This transaction has a split in ~a."),
                                                 {clean (name->c_str ())})));
                break;
            }
    if (mode == "brief")
        describe_transaction_links (tx, false);
}

void describe_document (GncInvoice* doc, const std::string& mode)
{
    if (mode != "brief")
        say (fill (_("You are examining ~a for ~a."),
                   {entity (doc_label (doc)),
                    entity (sentence_end (owner_label (gncInvoiceGetOwner (doc))))}));
    if (mode == "where")
        return;
    optional_text (_("Notes: ~a"), gncInvoiceGetNotes (doc));
    if (mode == "full")
    {
        if (gncInvoiceIsPosted (doc))
        {
            const auto due = doc_due (doc);
            say (fill (_("It was posted on ~a."), {shell_date (gncInvoiceGetDatePosted (doc))}));
            if (due)
                say (fill (_("The due date is ~a."), {shell_date (*due)}));
            else
                say (_("No recorded due date."));
        }
        else
            say (_("This is an unposted draft."));
    }
    describe_link (_("Document link"), clean (gncInvoiceGetDocLink (doc)));
}

ListingRef owner_listing ()
{
    auto plan = std::make_shared<ListingPlan> (ListingPlan::Type::owner_documents);
    plan->kinds = {"invoice", "bill", "credit", "voucher", "payment"};
    return plan;
}
}

// ---------------------------------------------------------------- Views

const GncOwner* focus_owner (const Row& room)
{
    if (room.kind == Kind::owner) return room.owner;
    if (room.kind == Kind::document) return gncInvoiceGetOwner (room.invoice);
    return nullptr;
}

std::string focus_key (const Row& room)
{
    switch (room.kind)
    {
    case Kind::account: return guid_key (room.account);
    case Kind::transaction: return guid_key (room.trans);
    case Kind::document: return guid_key (room.invoice);
    case Kind::owner:
    {
        char buffer[GUID_ENCODING_LENGTH + 1];
        guid_to_string_buff (gncOwnerGetGUID (room.owner), buffer);
        return buffer;
    }
    default: return kind_name (room.kind);
    }
}

std::string transaction_title (Transaction* tx)
{
    return shell_date (xaccTransGetDate (tx)) + "  " + clean (xaccTransGetDescription (tx));
}

std::string focus_title (const Row& room)
{
    switch (room.kind)
    {
    case Kind::account: return account_path (room.account);
    case Kind::owner: return owner_label (room.owner);
    case Kind::transaction: return transaction_title (room.trans);
    case Kind::document: return doc_label (room.invoice);
    default: return "/";
    }
}

Ref focus_up (const Row& room, const Frame* parent, const Ref& home)
{
    switch (room.kind)
    {
    case Kind::account:
    {
        auto a = gnc_account_get_parent (room.account);
        return xaccAccountGetType (a) == ACCT_TYPE_ROOT ? home : Ref{account_row (a)};
    }
    case Kind::document: return owner_row (focus_owner (room));
    case Kind::transaction:
    {
        auto split = origin_split (parent);
        auto a = split ? xaccSplitGetAccount (split) : source_account (parent);
        return a ? Ref{account_row (a)} : home;
    }
    default: return home;
    }
}

// Dated views return a listing plan. Immediate views supply a complete frame.
Contents focus_contents (const Ref& room, const Frame* parent)
{
    const auto& row = as_row (*room);
    switch (row.kind)
    {
    case Kind::account:
        return PlanRef{std::make_shared<ListingPlan> (ListingPlan::Type::account)};
    case Kind::owner: return PlanRef{owner_listing ()};
    case Kind::transaction: return transaction_frame (room, parent);
    case Kind::document: return document_frame (room);
    default: return simple_frame (room, children (row.account), "No accounts.");
    }
}

std::vector<Link> focus_links (const Row& room)
{
    if (room.kind == Kind::transaction) return transaction_links (room.trans);
    if (room.kind == Kind::document) return document_links (room.invoice);
    return {};
}

void describe_focus (const Row& room, const std::string& mode, const Item* source)
{
    if (mode == "brief")
        say (row_label (room));
    switch (room.kind)
    {
    case Kind::account: describe_account (room.account, mode); break;
    case Kind::owner:
        if (mode != "brief")
            say (fill (_("You are viewing ~a."),
                       {entity (sentence_end (owner_label (room.owner)))}));
        if (mode == "full")
            render_owner (room.owner, {}, "compact");
        break;
    case Kind::transaction: describe_transaction (room.trans, mode, source); break;
    case Kind::document: describe_document (room.invoice, mode); break;
    default:
        if (mode != "brief")
            say (_("You are at the top of the book."));
        if (mode == "full")
            say (_("Choose a top-level account or type help to explore business records."));
    }
}

// ---------------------------------------------------------------- Application

namespace
{
class BookApp final : public App
{
public:
    BookApp () : m_root{gnc_get_current_root_account ()}
    {
        auto home = std::make_shared<Row> (Kind::book);
        home->account = m_root;
        m_home = std::move (home);
    }

    Ref home () override { return m_home; }
    std::string kind (const Item& room) override { return kind_name (as_row (room).kind); }
    std::string key (const Item& room) override { return focus_key (as_row (room)); }
    std::string title (const Item& room) override { return focus_title (as_row (room)); }
    std::string label (const Item& room) override { return row_label (as_row (room)); }
    bool is_root (const Item& room) override { return as_row (room).kind == Kind::book; }
    bool is_hierarchy (const Item& room) override { return as_row (room).kind == Kind::account; }

    std::string crumb (const Item& room, const PlanRef& listing) override
    {
        const auto& row = as_row (room);
        if (row.kind == Kind::account) return "Account  " + focus_title (row);
        if (row.kind == Kind::transaction) return "Transaction";
        if (row.kind != Kind::book) return focus_title (row);
        const auto plan = std::static_pointer_cast<const ListingPlan> (listing);
        if (plan && plan->type == ListingPlan::Type::find)
            return "Book > Search  " + plan->term;
        if (plan && plan->type == ListingPlan::Type::documents && plan->kinds.size () == 1)
        {
            auto kind = plan->kinds.front ();
            kind[0] = static_cast<char> (g_ascii_toupper (kind[0]));
            return "Book > " + kind + "s"
                + (plan->status.empty () ? "" : " (" + plan->status + ")");
        }
        return "Book";
    }

    void narrate (const Item& room, const std::string& mode, const Item* source) override
    {
        describe_focus (as_row (room), mode, source);
    }
    Contents contents (const Ref& room, const Frame* parent) override
    {
        return focus_contents (room, parent);
    }
    FramePtr load (const FramePtr& frame, const PlanRef& plan, const std::any& request) override
    {
        const auto spec = std::any_cast<std::optional<DateSpec>> (&request);
        return listing_frame (frame, std::static_pointer_cast<const ListingPlan> (plan),
                              spec ? *spec : std::nullopt, m_business, m_activity);
    }
    Ref up (const Ref& room, const Frame* parent) override
    {
        return focus_up (as_row (*room), parent, m_home);
    }
    std::vector<Link> links (const Item& room) override { return focus_links (as_row (room)); }

    Commands commands (const Ref& room, const std::vector<Link>& links, bool history,
                       bool sibling, const std::string& period_mode) override
    {
        const auto& row = as_row (*room);
        const auto owner = focus_owner (row);
        return book::commands (row.kind, owner ? owner_kind (owner) : "", links, history,
                               sibling, period_mode,
                               [this](const std::string& k) { return m_business.available (k); });
    }

    Choice find (const Ref& room, const std::string& kind, const std::string& name) override
    {
        const auto& row = as_row (*room);
        auto contains = [&name](const char* text) { return contains_ci (clean (text), name); };
        if (kind == "account")
            return {"account", account_matches (m_root, row.kind == Kind::account
                                                ? row.account : nullptr, name), ""};
        if (is_owner (kind))
        {
            Choice choice{"owner", {}, ""};
            for (auto o : m_business.owners (kind))
                if (contains (gncOwnerGetID (o)) || contains (gncOwnerGetName (o)))
                    choice.rooms.push_back (owner_row (o));
            return choice;
        }
        Choice choice{"document", {}, ""};
        for (auto d : m_business.documents ())
            if (doc_kind (d) == kind && contains (gncInvoiceGetID (d)))
                choice.rooms.push_back (doc_row (d));
        return choice;
    }

    std::vector<std::string> names (const Ref& room, const std::string& kind) override
    {
        const auto& row = as_row (*room);
        std::vector<std::string> result;
        if (kind == "account" && row.kind == Kind::account)
            for (auto a : take_vector<Account> (gnc_account_get_children_sorted (row.account)))
                result.push_back (clean (xaccAccountGetName (a)));
        const auto& all = directory (kind);
        result.insert (result.end (), all.begin (), all.end ());
        return result;
    }

    FramePtr show (const Ref& room, Refs rows, const std::string& empty) override
    {
        return simple_frame (room, std::move (rows), empty);
    }

    // Commands specific to the book. The shell handles the rest.
    void execute (Shell& sh, const Plan& plan) override
    {
        const auto room = sh.room ();
        const auto& row = as_row (*room);
        if (auto find = std::any_cast<FindCmd> (&plan.data))
            sh.redraw ("listing", [&]
            {
                if (row.kind != Kind::account)
                    sh.to_root ();
                auto listing = std::make_shared<ListingPlan> (ListingPlan::Type::find);
                listing->term = find->term;
                sh.load (listing, {});
            });
        else if (auto reg = std::any_cast<RegisterCmd> (&plan.data))
            sh.redraw ("listing", [&]
            {
                auto listing = std::make_shared<ListingPlan> (ListingPlan::Type::register_);
                listing->tree = reg->tree;
                sh.load (listing, request (reg->spec));
            });
        else if (std::any_cast<ChildrenCmd> (&plan.data))
            sh.redraw ("listing", [&] { sh.show (children (row.account), "No subaccounts."); });
        else if (std::any_cast<AccountsCmd> (&plan.data))
            sh.redraw ("listing", [&]
            {
                sh.to_root ();
                sh.show (children (m_root), "No accounts.");
            });
        else if (auto owners = std::any_cast<OwnersCmd> (&plan.data))
            sh.redraw ("listing", [&]
            {
                sh.to_root ();
                Refs rows;
                for (auto o : m_business.owners (owners->kind))
                    rows.push_back (owner_row (o));
                sh.show (std::move (rows), "No owners.");
            });
        else if (std::any_cast<EndOwnerCmd> (&plan.data))
        {
            auto owner = const_cast<GncOwner*> (focus_owner (row));
            say (owner_label (gncOwnerGetEndOwner (owner)));
        }
        else if (auto query = std::any_cast<QueryCmd> (&plan.data))
            run_query (sh, row, *query);
    }

    void command_help (const Command& e, const Frame& frame) override
    {
        if (e.name == "account")
            say ("Use accounts for the whole book or account NAME to open a child by name.");
        else if (e.name == "look" && as_row (*frame.room).kind == Kind::transaction)
            say ("Restore the split list. Type a split number to open its account.");
    }
    void topic_help (const std::string&) override { period_help ("period"); }
    std::string menu_name (const Item& room, const std::string& title) override
    {
        return as_row (room).kind == Kind::book ? "Book" : title;
    }
    std::string row_hint (const Frame& frame) override
    {
        switch (item_kind_of (*frame.index->front ()))
        {
        case Kind::split:
            return as_row (*frame.room).kind == Kind::transaction
                ? "Open account" : "Open transaction";
        case Kind::payment: return "Open transaction";
        case Kind::entry:
            return item_kind_of (*frame.index->back ()) == Kind::split
                ? "Open line account or payment transaction" : "Open line account";
        default: return "Open a row";
        }
    }
    void menu_footer (const Commands& entries) override
    {
        if (std::any_of (entries.begin (), entries.end (), command_dated))
        {
            say ("  Replace period with last-month or two dates, e.g. 2025-01-01 2025-01-31.");
            say ("  Type help period for all date options.");
        }
        if (std::any_of (entries.begin (), entries.end (), command_documents))
            status_help ();
    }
    std::string item_kind (const Item& item) override { return kind_name (item_kind_of (item)); }
    std::string describe_window (const WindowRef& window) override
    {
        const auto w = std::static_pointer_cast<const DateWindow> (window);
        if (w->period == w->anchor)
            return shell_range (w->period);
        return shell_range (w->period) + " (anchor " + shell_range (w->anchor) + ")";
    }

private:
    static bool is_owner (const std::string& k)
    {
        return k == "customer" || k == "vendor" || k == "job" || k == "employee";
    }
    static std::any request (const DateSpec& spec)
    {
        return spec.type == DateSpec::Type::none
            ? std::optional<DateSpec>{} : std::optional<DateSpec>{spec};
    }

    void run_query (Shell& sh, const Row& row, const QueryCmd& query)
    {
        using Type = ListingPlan::Type;
        const auto& spec = query.spec;
        const bool explicit_ = spec.type != DateSpec::Type::none;
        const auto owner = focus_owner (row);
        switch (query.subject.type)
        {
        case Type::balance:
            sh.redraw ("listing", [&]
            {
                const auto p = shell_period (spec);
                date_banner (p, explicit_);
                render_owner (owner, p, p ? "statement" : "balance");
            });
            break;
        case Type::latest_payment:
            sh.redraw ("listing", [&]
            {
                const auto p = shell_period (spec);
                Refs items;
                for (const auto& r : latest_payment (owner, p))
                    items.push_back (r);
                Render render = [p, explicit_, items]
                {
                    date_banner (p, explicit_);
                    numbered (items, 1, "No matching payment.");
                };
                sh.display (make_frame (sh.room (), items, render, open_payment));
            });
            break;
        default:
            sh.redraw ("listing", [&]
            {
                if (query.subject.type == Type::documents)
                    sh.to_root ();
                sh.load (std::make_shared<ListingPlan> (query.subject), request (spec));
            });
        }
    }

    // Build only the requested directory, once per read-only session.
    const std::vector<std::string>& directory (const std::string& kind)
    {
        auto it = m_directories.find (kind);
        if (it != m_directories.end ())
            return it->second;
        std::vector<std::string> items;
        if (kind == "account")
            for (auto a : take_vector<Account> (gnc_account_get_descendants_sorted (m_root)))
                items.push_back (account_path (a));
        else if (is_owner (kind))
            for (auto o : m_business.owners (kind))
            {
                items.push_back (clean (gncOwnerGetName (o)));
                items.push_back (clean (gncOwnerGetID (o)));
            }
        else
            for (auto d : m_business.documents ())
                if (doc_kind (d) == kind)
                    items.push_back (clean (gncInvoiceGetID (d)));
        return m_directories.emplace (kind, std::move (items)).first->second;
    }

    Account* m_root;
    Ref m_home;
    Business m_business;
    ActivityIndex m_activity;
    std::unordered_map<std::string, std::vector<std::string>> m_directories;
};
}
}

namespace gnc::shell
{
void run_book_shell ()
{
    set_char_ops ({
        [](char32_t c) { return g_unichar_iszerowidth (c) ? 0 : g_unichar_iswide (c) ? 2 : 1; },
        [](char32_t c) -> char32_t { return g_unichar_tolower (g_unichar_toupper (c)); }});
    TerminalStyle style;
    book::BookApp app;
    run_shell (app);
}
}
