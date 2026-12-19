// SPDX-License-Identifier: GPL-2.0-or-later
// Book rows as numbered lists, settlements, statements and dated listings.
#include "book.hpp"

#include <algorithm>

#include "gnc-ui-util.h"

namespace gnc::shell::book
{
// ---------------------------------------------------------------- Columns

std::string allocation_label (Allocation a)
{
    switch (a)
    {
    case Allocation::cash: return "Bank/cash payment";
    case Allocation::offset: return "Lot offset";
    case Allocation::posting: return "Document posting";
    default: return "Other allocation";
    }
}

std::string lot_label (const GncInvoice* d) { return d ? doc_label (d) : "Unallocated lot"; }

std::vector<std::string> format_amounts (const Amounts& amounts)
{
    std::vector<std::string> result;
    for (const auto& m : amounts)
        result.push_back (money (m));
    std::sort (result.begin (), result.end ());
    return result;
}

namespace
{
using RowText = std::function<std::string (const Row&)>;

Column col (const char* title, ColumnRole role, RowText text, bool optional = false)
{
    return {title, role, [text](const Item& item) { return text (as_row (item)); }, optional};
}

std::string optional_money (const std::optional<Money>& m) { return m ? money (*m) : ""; }
std::string description (Transaction* tx) { return clean (xaccTransGetDescription (tx)); }
std::string split_description (const Split* s) { return description (xaccSplitGetParent (s)); }
Money split_value (const Split* s)
{
    return {xaccTransGetCurrency (xaccSplitGetParent (s)), xaccSplitGetValue (s)};
}
Money split_amount (const Split* s)
{
    return {xaccAccountGetCommodity (xaccSplitGetAccount (s)), xaccSplitGetAmount (s)};
}

// Exact quantities: "300", or a reduced fraction such as "3/2".
std::string quantity (gnc_numeric n)
{
    n = gnc_numeric_reduce (n);
    auto s = std::to_string (n.num);
    if (n.denom > 1)
        s += "/" + std::to_string (n.denom);
    else if (n.denom < 0)
        s = std::to_string (n.num * -n.denom);
    return s;
}

Column date_column ()
{
    return col ("Date", ColumnRole::fixed, [](const Row& r) { return shell_date (r.date); });
}
Column balance_column ()
{
    return col ("Balance", ColumnRole::number,
                [](const Row& r) { return optional_money (r.balance); }, true);
}
Column account_column ()
{
    return col ("Account", ColumnRole::entity,
                [](const Row& r) { return account_path (xaccSplitGetAccount (r.split)); });
}
Column amount_column ()
{
    return col ("Amount", ColumnRole::number,
                [](const Row& r) { return money (split_amount (r.split)); });
}
Column type_column ()
{
    return col ("Type", ColumnRole::fixed,
                [](const Row& r) { return allocation_label (r.allocation); });
}
Column payment_description_column ()
{
    return col ("Description", ColumnRole::text,
                [](const Row& r) { return split_description (r.split); });
}
Column row_amount_column ()
{
    return col ("Amount", ColumnRole::number,
                [](const Row& r) { return optional_money (r.amount); });
}
Column links_column ()
{
    return col ("Links", ColumnRole::entity, [](const Row& r)
    {
        return transaction_links_label (r.kind == Kind::split
                                        ? xaccSplitGetParent (r.split) : r.trans);
    }, true);
}

std::string doc_status (GncInvoice* d)
{
    if (!gncInvoiceIsPosted (d))
        return "Draft";
    const auto due = doc_due (d);
    auto open = doc_open (d);
    const bool credit = doc_kind (d) == "credit";
    if (open && credit)
        open->value = gnc_numeric_neg (open->value);
    return "Posted  Due " + (due ? shell_date (*due) : "unknown") + "  "
        + (credit ? "Unapplied credit" : "Open") + " " + (open ? money (*open) : "unknown");
}
}

std::vector<Column> split_columns ()
{
    return {account_column (),
            col ("Memo", ColumnRole::text,
                 [](const Row& r) { return clean (xaccSplitGetMemo (r.split)); }, true),
            col ("Action", ColumnRole::text,
                 [](const Row& r) { return clean (xaccSplitGetAction (r.split)); }, true),
            col ("R", ColumnRole::fixed,
                 [](const Row& r) { return std::string (1, xaccSplitGetReconcile (r.split)); }),
            amount_column (),
            col ("Value", ColumnRole::number,
                 [](const Row& r) { return money (split_value (r.split)); })};
}

std::vector<Column> columns_for (Kind kind, bool grid)
{
    std::vector<Column> cols;
    switch (kind)
    {
    case Kind::split:
        cols = {date_column (),
                col ("Description", ColumnRole::text,
                     [](const Row& r) { return r.prefix + split_description (r.split); }),
                account_column (), amount_column (),
                col ("Value", ColumnRole::number, [](const Row& r)
                {
                    return r.show_value ? money (split_value (r.split)) : std::string{};
                }, true),
                balance_column ()};
        if (grid) cols.push_back (links_column ());
        break;
    case Kind::transaction:
        cols = {date_column (),
                col ("Description", ColumnRole::text,
                     [](const Row& r) { return description (r.trans); }),
                col ("Amount", ColumnRole::number,
                     [](const Row& r) { return join (format_amounts (r.amounts), ", "); }),
                balance_column ()};
        if (grid) cols.push_back (links_column ());
        break;
    case Kind::entry:
        cols = {date_column (),
                col ("Description", ColumnRole::text,
                     [](const Row& r) { return clean (gncEntryGetDescription (r.entry)); }),
                col ("Account", ColumnRole::entity, [](const Row& r)
                {
                    return r.account ? account_path (r.account)
                        : std::string{"No assigned account"};
                }),
                col ("Qty", ColumnRole::number,
                     [](const Row& r) { return quantity (r.quantity); }),
                col ("Unit", ColumnRole::number, [](const Row& r) -> std::string
                {
                    return xaccPrintAmount (r.price.value,
                                            gnc_price_print_info (r.price.commodity, FALSE));
                }),
                col ("Discount", ColumnRole::number,
                     [](const Row& r) { return money (r.discount); }),
                col ("Tax", ColumnRole::number, [](const Row& r) { return money (r.tax); }),
                col ("Total", ColumnRole::number, [](const Row& r) { return money (r.total); })};
        break;
    case Kind::owner:
        cols = {col ("Owner", ColumnRole::entity,
                     [](const Row& r) { return owner_label (r.owner); }),
                col ("Currency", ColumnRole::fixed, [](const Row& r) -> std::string
                {
                    auto c = gncOwnerGetCurrency (r.owner);
                    return c ? gnc_commodity_get_mnemonic (c) : "";
                }),
                col ("Status", ColumnRole::fixed, [](const Row& r) -> std::string
                {
                    return gncOwnerGetActive (r.owner) ? "" : "inactive";
                })};
        break;
    case Kind::payment:
        cols = {date_column (), type_column (), row_amount_column (),
                payment_description_column ()};
        break;
    case Kind::statement:
        cols = {date_column (),
                col ("Document", ColumnRole::entity,
                     [](const Row& r) { return lot_label (r.document); }),
                type_column (), payment_description_column (), row_amount_column (),
                balance_column ()};
        break;
    case Kind::document:
        // A mixed owner timeline puts payments under the same headings as documents.
        cols = {date_column (),
                col ("Document", ColumnRole::entity, [](const Row& r)
                {
                    return r.kind == Kind::payment ? allocation_label (r.allocation)
                        : doc_label (r.invoice);
                }),
                col ("Owner / details", ColumnRole::text, [](const Row& r)
                {
                    return r.kind == Kind::payment ? split_description (r.split)
                        : owner_label (gncInvoiceGetOwner (r.invoice));
                }),
                col ("Amount", ColumnRole::number, [](const Row& r)
                {
                    if (r.kind == Kind::payment) return optional_money (r.amount);
                    return money (gncInvoiceGetCurrency (r.invoice),
                                  gncInvoiceGetTotal (r.invoice));
                }),
                col ("Status", ColumnRole::fixed, [](const Row& r)
                {
                    return r.kind == Kind::payment ? std::string{} : doc_status (r.invoice);
                })};
        break;
    case Kind::book:
    case Kind::account:
        break;
    }
    return cols;
}

Line statement_edge (const std::string& label, const Money& total)
{
    Line line;
    for (const auto& c : columns_for (Kind::statement))
        line.push_back (c.title == "Date" ? label
                        : c.title == "Balance" ? money (total) : "");
    return line;
}

bool tabular (const Row& r)
{
    return !r.posting && r.kind != Kind::book && r.kind != Kind::account;
}

std::string row_label (const Row& r)
{
    if (r.posting)
        return fill (_("~a  ~a  Posting for ~a"),
                     {shell_date (r.date), description (r.trans), doc_label (r.posting)});
    if (r.kind == Kind::book)
        return "/";
    if (r.kind == Kind::account)
        return style (Role::entity, account_path (r.account));
    std::vector<std::string> labels;
    for (const auto& column : columns_for (r.kind))
    {
        const auto text = column.text (r);
        if (text.empty () && (r.kind == Kind::owner || column.optional))
            continue;
        if (column.role == ColumnRole::number
            && (r.kind == Kind::split || r.kind == Kind::entry || column.title == "Balance"))
            labels.push_back (column.title + " " + text);
        else if (column.role == ColumnRole::entity
                 || (r.kind == Kind::document && column.role == ColumnRole::text))
            labels.push_back (style (Role::entity, text));
        else
            labels.push_back (text);
    }
    return join (labels, "  ");
}

// ---------------------------------------------------------------- Tables

static std::optional<int> render_table (const Refs& items, int first, bool terminal,
                                        const std::function<bool (Split*)>& origin)
{
    const bool documents = std::any_of (items.begin (), items.end (), [](const Ref& r)
    {
        return as_row (*r).kind == Kind::document;
    });
    const auto kind = documents ? Kind::document : as_row (*items.front ()).kind;
    const auto index = [&origin](const Item& item, int i)
    {
        return "[" + std::to_string (i) + "]"
            + (origin && origin (as_row (item).split) ? "*" : "");
    };
    const auto grid = render_rows (origin ? split_columns () : columns_for (kind, true),
                                   items, index, first,
                                   terminal ? std::optional<int>{terminal_width ()}
                                            : std::nullopt);
    // Balance, Amount and Total are the last numeric columns in their grids.
    if (!grid.widths || origin || (kind != Kind::split && kind != Kind::entry))
        return {};
    int last = -1;
    for (size_t i = 0; i < grid.specs.size (); ++i)
        if (grid.specs[i].role == ColumnRole::number)
            last = static_cast<int> (i);
    int edge = 2 * last;
    for (int i = 0; i <= last; ++i)
        edge += (*grid.widths)[i];
    return edge;
}

std::optional<int> numbered (const Refs& items, int first, const std::string& empty,
                             const std::function<bool (Split*)>& origin)
{
    const bool terminal = screen_capable ();
    if (!empty.empty () && items.empty ())
        say (empty);
    if (!items.empty () && tabular (as_row (*items.front ())) && (terminal || origin))
        return render_table (items, first, terminal, origin);
    for (const auto& item : items)
        say (style (Role::shortcut, "[" + std::to_string (first++) + "]") + " "
             + row_label (as_row (*item)));
    return {};
}

void render_settlement (const Settlement& s, const Total& total)
{
    total ("Posted", money (s.posted));
    total ("Net applied", money (s.applied));
    total (gnc_numeric_negative_p (s.balance.value) ? "Remaining credit" : "Outstanding",
           money (s.balance.commodity, gnc_numeric_abs (s.balance.value)));
    if (s.overdue) say (style (Role::warning, "Overdue"));
    if (s.status == "credit-applied") say ("Credit fully applied.");
    else if (s.status == "credit-open") say ("Credit remains open.");
    else if (s.status == "excess") say ("Excess credit.");
    else if (s.status == "unpaid") say ("No allocations recorded.");
    else if (s.status == "partial") say ("Not fully settled.");
    else if (s.status == "cash")
        say ("Settled by bank/cash on " + shell_date (*s.paid_on ()) + ".");
    else say ("Closed. Cash settlement date not established.");
}

static void render_statement (const Statement& statement)
{
    const auto specs = columns_for (Kind::statement);
    std::vector<Line> lines{statement_edge ("Opening", statement.opening)};
    for (const auto& row : statement.rows)
    {
        Line line;
        for (const auto& c : specs)
            line.push_back (c.text (*row));
        lines.push_back (std::move (line));
    }
    lines.push_back (statement_edge ("Closing", statement.closing));
    render_grid (specs, lines, interactive_terminal ()
                 ? std::optional<int>{terminal_width ()} : std::nullopt);
}

void render_owner (const GncOwner* owner, const OptPeriod& period, const std::string& mode)
{
    if (mode != "compact")
        say (style (Role::entity, owner_label (owner)));
    const auto balances = owner_balances (owner, period, mode);
    if (balances.totals.empty ())
        say ("No posted owner lots found.");
    for (const auto& lot : balances.lots)
        say (lot_label (lot.document) + "  " + money (lot.amount));
    for (const auto& total : balances.totals)
    {
        if (mode == "statement")
            render_statement (total);
        else
            say ("Net open  " + money (total.closing));
    }
}

// ---------------------------------------------------------------- Listings

Refs children (Account* a)
{
    Refs rows;
    for (auto child : take_vector<Account> (gnc_account_get_children_sorted (a)))
        rows.push_back (account_row (child));
    return rows;
}

Ref open_payment (const Ref& r)
{
    const auto& row = as_row (*r);
    if (row.kind != Kind::split && row.kind != Kind::payment)
        return r;
    return transaction_row ({row.split});
}

void date_banner (const OptPeriod& p, bool explicit_)
{
    if (p)
        say (style (Role::warning, "[Date filter]") + " " + shell_range (*p));
    else if (explicit_)
        say (style (Role::warning, "[All dates]"));
}

FramePtr simple_frame (Ref room, Refs items, const std::string& empty)
{
    return row_frame (std::move (room), std::move (items), [] {},
                      [empty](const Refs& xs, int first, bool) { numbered (xs, first, empty); });
}

std::string listing_default (ListingPlan::Type type, bool interactive)
{
    switch (type)
    {
    case ListingPlan::Type::register_: return "inherit";
    case ListingPlan::Type::documents:
    case ListingPlan::Type::find: return interactive ? "latest" : "all";
    case ListingPlan::Type::balance:
    case ListingPlan::Type::latest_payment: return "all";
    default: return "latest";
    }
}

static DateSpec default_spec (ListingPlan::Type type)
{
    const auto name = listing_default (type, interactive_terminal ());
    DateSpec spec;
    spec.type = name == "inherit" ? DateSpec::Type::inherit
        : name == "latest" ? DateSpec::Type::latest : DateSpec::Type::all;
    return spec;
}

namespace
{
/* A query returns rows for a period, or only visits their dates. */
using Query = std::function<Listing (const OptPeriod&, const Visit*)>;
using Footer = std::function<void (const OptPeriod&, std::optional<int>)>;

struct Options_
{
    std::string title;
    Open open;
    Footer footer;
    Refs prefix;
};
}

// Bind the filters once. The same query visits matching dates without
// building rows, then supplies items and a row constructor for the window.
FramePtr listing_frame (const FramePtr& frame, const ListingRef& plan,
                        const std::optional<DateSpec>& request, Business& business,
                        ActivityIndex& index)
{
    using Type = ListingPlan::Type;
    const auto room = frame->room;
    const auto& focus = as_row (*room);

    auto window = [&](const std::function<void (const Visit&)>& scan) -> DateWindowRef
    {
        const auto spec = request ? *request : default_spec (plan->type);
        const auto previous = std::static_pointer_cast<const DateWindow> (frame->window);
        const auto old = std::static_pointer_cast<const ListingPlan> (frame->listing);
        if (spec.type == DateSpec::Type::inherit && old
            && (old->type == Type::account || old->type == Type::register_))
            return previous;
        return listing_window (spec, previous, [&]() -> const std::vector<time64>&
        {
            return index.get (room.get (), plan->repr (), gnc_time64_get_today_start (), scan);
        });
    };
    auto activity = [&](bool tree, const std::string& term, bool register_) -> Query
    {
        auto account = focus.account;
        return [account, tree, term, register_](const OptPeriod& p, const Visit* visit)
        {
            return account_list (account, tree, p, term, register_, visit);
        };
    };
    auto documents = [&](const GncOwner* owner) -> Query
    {
        return [&business, owner, plan](const OptPeriod& p, const Visit* visit)
        {
            int skipped = 0;
            Listing result{business_list (business, owner, *plan, p, visit, skipped), {}};
            if (skipped > 0)
                say ("Skipped " + std::to_string (skipped)
                     + " with unknown balance or due date.");
            return result;
        };
    };
    auto rows = [&](const Query& query, const std::string& empty, Options_ options)
    {
        const auto range = window ([&](const Visit& visit) { query ({}, &visit); });
        const OptPeriod p = range ? OptPeriod{range->period} : std::nullopt;
        const int n = static_cast<int> (options.prefix.size ());
        auto heading = [](const std::string& text) { say (style (Role::heading, text)); };
        Render intro = [n, p, title = options.title, heading]
        {
            if (n > 0)
                heading ("Subaccounts");
            else
            {
                if (!title.empty ()) heading (title);
                date_banner (p, true);
            }
        };
        Body body = [n, p, empty, footer = options.footer, heading]
            (const Refs& xs, int first, bool last)
        {
            // A page can straddle the subaccount and transaction tables.
            const int count = first > n ? 0
                : std::min<int> (static_cast<int> (xs.size ()), n + 1 - first);
            const Refs head{xs.begin (), xs.begin () + count};
            const Refs rest{xs.begin () + count, xs.end ()};
            if (count > 0)
                numbered (head, first);
            if (last || !rest.empty ())
            {
                if (n > 0)
                {
                    heading ("Transactions including subaccounts");
                    date_banner (p, true);
                }
                const auto edge = numbered (rest, first + count, empty);
                if (last && footer)
                    footer (p, edge);
            }
        };
        auto listing = query (p, nullptr);
        Refs items = std::move (options.prefix);
        items.insert (items.end (), listing.items.begin (), listing.items.end ());
        Open build = listing.build;
        if (build && n > 0)
            build = [inner = listing.build](const Ref& x) -> Ref
            {
                return dynamic_cast<const Row*> (x.get ()) ? x : inner (x);
            };
        return row_frame (room, std::move (items), intro, body, options.open, plan, range, build);
    };

    switch (plan->type)
    {
    case Type::account:
        return rows (activity (true, "", false), "No transactions.",
                     {"Transactions", {}, {}, children (focus.account)});
    case Type::register_:
    {
        auto account = focus.account;
        const bool tree = plan->tree;
        Footer balances = [account, tree](const OptPeriod& p, std::optional<int> edge)
        {
            for (const auto& [label, amounts] : account_balances (account, p, tree))
                render_footer (edge ? edge : screen_capable () && p ? std::optional<int>{32}
                               : std::nullopt, label, format_amounts (amounts));
        };
        return rows (activity (tree, "", true), "No matching splits.",
                     {"", open_payment, balances, {}});
    }
    case Type::find:
        return rows (activity (focus.kind == Kind::book, plan->term, false),
                     "No matching transactions.", {});
    case Type::documents:
        return rows (documents (nullptr), "No matching documents.", {});
    case Type::owner_documents:
    {
        const bool payments_only = plan->kinds == std::vector<std::string>{"payment"};
        return rows (documents (focus.owner), "No documents.",
                     {payments_only ? "Payments" : "Documents and payments",
                      open_payment, {}, {}});
    }
    case Type::statement:
    {
        auto owner = focus.owner;
        const auto range = window ([owner](const Visit& visit) { statement_dates (owner, visit); });
        const OptPeriod p = range ? OptPeriod{range->period} : std::nullopt;
        Render render = [owner, p]
        {
            date_banner (p, true);
            render_owner (owner, p, "statement");
        };
        return make_frame (room, {}, render, {}, plan, range);
    }
    default:
        throw ShellError{"Unsupported listing."};
    }
}
}
