// SPDX-License-Identifier: GPL-2.0-or-later
// Accounts, owners, documents, settlements and the queries over them.
#include "book.hpp"

#include <algorithm>
#include <cstring>
#include <map>

#include "Account.hpp"
#include "gnc-session.h"
#include "gnc-ui-util.h"
#include "gncBusiness.h"
#include "qofquery.h"

namespace gnc::shell::book
{
std::string fill (const char* message, std::initializer_list<std::string> args)
{
    std::string result;
    auto arg = args.begin ();
    for (const char* p = message; *p; ++p)
    {
        if (p[0] == '~' && p[1] == 'a')
        {
            if (arg != args.end ())
                result += *arg++;
            ++p;
        }
        else
            result += *p;
    }
    return result;
}

const char* kind_name (Kind kind)
{
    static const char* names[] = {"book", "account", "owner", "transaction", "document",
                                  "split", "payment", "entry", "statement"};
    return names[static_cast<int> (kind)];
}

Kind item_kind_of (const Item& item)
{
    if (auto row = dynamic_cast<const Row*> (&item))
        return row->kind;
    return dynamic_cast<const GroupItem*> (&item) ? Kind::transaction : Kind::split;
}

// ---------------------------------------------------------------- Amounts

static gnc_numeric checked (gnc_numeric n)
{
    if (gnc_numeric_check (n) != GNC_ERROR_OK)
        throw ShellError{"Amount out of range."};
    return n;
}

gnc_numeric add (gnc_numeric a, gnc_numeric b)
{
    return checked (gnc_numeric_add (a, b, GNC_DENOM_AUTO,
                                     GNC_HOW_DENOM_EXACT | GNC_HOW_RND_NEVER));
}

gnc_numeric subtract (gnc_numeric a, gnc_numeric b) { return add (a, gnc_numeric_neg (b)); }

std::string money (const gnc_commodity* c, gnc_numeric n)
{
    if (!c)
        throw ShellError{"Missing commodity."};
    return std::string{xaccPrintAmount (n, gnc_commodity_print_info (c, FALSE))}
        + " " + gnc_commodity_get_mnemonic (c);
}

std::string account_path (const Account* a)
{
    std::vector<std::string> names;
    for (; a && xaccAccountGetType (a) != ACCT_TYPE_ROOT; a = gnc_account_get_parent (a))
        names.insert (names.begin (), clean (xaccAccountGetName (a)));
    return join (names, ":");
}

namespace
{
/** Add only like commodities. Never add different ones. */
class ByCommodity
{
public:
    void add_to (const gnc_commodity* c, gnc_numeric n)
    {
        if (!c) return;
        auto [it, fresh] = m_totals.try_emplace (gnc_commodity_get_unique_name (c), Money{c, n});
        if (!fresh)
            it->second.value = add (it->second.value, n);
    }
    Amounts amounts () const
    {
        Amounts result;
        for (const auto& entry : m_totals)
            result.push_back (entry.second);
        return result;
    }
private:
    std::map<std::string, Money> m_totals;
};

time64 split_date (const Split* s) { return xaccTransGetDate (xaccSplitGetParent (s)); }
gnc_commodity* unit (const Split* s)
{
    return xaccAccountGetCommodity (xaccSplitGetAccount (s));
}
bool split_before (const Split* a, const Split* b) { return xaccSplitOrder (a, b) < 0; }
bool split_newer (const Split* a, const Split* b) { return split_before (b, a); }

gnc_numeric debt (const Split* s)
{
    const auto v = xaccSplitGetAmount (s);
    return xaccAccountGetType (xaccSplitGetAccount (s)) == ACCT_TYPE_PAYABLE
        ? gnc_numeric_neg (v) : v;
}

gnc_numeric sum (const std::vector<Split*>& splits)
{
    auto total = gnc_numeric_zero ();
    for (auto s : splits)
        total = add (total, debt (s));
    return total;
}

std::vector<Split*> activity (GNCLot* lot)
{
    const time64 end = gnc_time64_get_today_end ();
    std::vector<Split*> result;
    for (auto s : to_vector<Split> (gnc_lot_get_split_list (lot)))
        if (split_date (s) <= end && !xaccTransGetVoidStatus (xaccSplitGetParent (s)))
            result.push_back (s);
    return result;
}

std::vector<Split*> doc_activity (GncInvoice* d)
{
    auto lot = gncInvoiceGetPostedLot (d);
    if (!lot || !gncInvoiceIsPosted (d))
        return {};
    return activity (lot);
}

time64 doc_date (const GncInvoice* d)
{
    return gncInvoiceIsPosted (d) ? gncInvoiceGetDatePosted (d) : gncInvoiceGetDateOpened (d);
}

// gncInvoiceCompare is ID-first. Preserve chronology across documents
// and payments, using the native order for equal document dates.
bool document_before (const GncInvoice* a, const GncInvoice* b)
{
    const time64 da = doc_date (a), db = doc_date (b);
    return da == db ? gncInvoiceCompare (a, b) < 0 : da < db;
}

bool owner_before (const GncOwner* a, const GncOwner* b)
{
    const int cmp = gncOwnerCompare (a, b);
    return cmp ? cmp < 0 : clean (gncOwnerGetID (a)) < clean (gncOwnerGetID (b));
}

bool belongs (const GncOwner* owner, const GncOwner* direct)
{
    return !owner || (direct && gncOwnerEqual (owner, gncOwnerGetType (owner) == GNC_OWNER_JOB
                                               ? direct : gncOwnerGetEndOwner (direct)));
}

GncOwnerType owner_type (const std::string& kind)
{
    return kind == "customer" ? GNC_OWNER_CUSTOMER : kind == "vendor" ? GNC_OWNER_VENDOR
        : kind == "job" ? GNC_OWNER_JOB : GNC_OWNER_EMPLOYEE;
}

GncInvoice* split_document (const Split* s)
{
    auto lot = xaccSplitGetLot (s);
    return lot ? gncInvoiceGetInvoiceFromLot (lot) : nullptr;
}

Allocation allocation (const Split* s)
{
    auto tx = xaccSplitGetParent (s);
    const char type = xaccTransGetTxnType (tx);
    if (type == TXN_TYPE_INVOICE) return Allocation::posting;
    if (type == TXN_TYPE_LINK) return Allocation::offset;
    if (type != TXN_TYPE_PAYMENT) return Allocation::other;
    auto cash = [](const Split* other)
    {
        const auto t = xaccAccountGetType (xaccSplitGetAccount (other));
        return t == ACCT_TYPE_BANK || t == ACCT_TYPE_CASH;
    };
    auto negative = [](const Split* x) { return gnc_numeric_negative_p (xaccSplitGetValue (x)); };
    bool any_cash = false, compatible = true;
    for (auto leg : to_vector<Split> (xaccTransGetSplitList (tx)))
    {
        if (gnc_numeric_zero_p (xaccSplitGetAmount (leg)))
            continue;
        const bool same = !negative (leg) == !negative (s);
        if (cash (leg))
        {
            any_cash = true;
            compatible = compatible && !same;
        }
        else
            compatible = compatible && same
                && xaccSplitGetAccount (s) == xaccSplitGetAccount (leg);
    }
    return any_cash && compatible ? Allocation::cash : Allocation::other;
}

RowRef payment_row (Split* s, gnc_numeric value, Allocation kind)
{
    auto r = std::make_shared<Row> (Kind::payment);
    r->split = s;
    r->date = split_date (s);
    r->allocation = kind;
    r->amount = Money{unit (s), value};
    return r;
}
RowRef payment_row (Split* s) { return payment_row (s, debt (s), allocation (s)); }

std::vector<GNCLot*> owner_lots (const GncOwner* owner)
{
    auto belongs_lot = [owner](GNCLot* lot)
    {
        if (auto d = gncInvoiceGetInvoiceFromLot (lot))
            return belongs (owner, gncInvoiceGetOwner (d));
        std::unique_ptr<GncOwner, decltype (&gncOwnerFree)> other{gncOwnerNew (), &gncOwnerFree};
        return gncOwnerGetOwnerFromLot (lot, other.get ()) && belongs (owner, other.get ());
    };
    std::vector<GNCLot*> lots;
    for (auto a : take_vector<Account> (
             gnc_account_get_descendants_sorted (gnc_get_current_root_account ())))
    {
        const auto type = xaccAccountGetType (a);
        if (type != ACCT_TYPE_PAYABLE && type != ACCT_TYPE_RECEIVABLE)
            continue;
        for (auto lot : take_vector<GNCLot> (xaccAccountGetLotList (a)))
            if (belongs_lot (lot))
                lots.push_back (lot);
    }
    return lots;
}

std::vector<Split*> payments (const GncOwner* owner, const OptPeriod& p)
{
    if (!owner)
        throw ShellError{"Choose an owner first."};
    std::vector<Split*> result;
    for (auto lot : owner_lots (owner))
        for (auto s : activity (lot))
            if (within (split_date (s), p)
                && xaccTransGetTxnType (xaccSplitGetParent (s)) != TXN_TYPE_INVOICE)
                result.push_back (s);
    return result;
}
}

// ---------------------------------------------------------------- Owners and documents

std::string owner_kind (const GncOwner* o)
{
    switch (gncOwnerGetType (o))
    {
    case GNC_OWNER_CUSTOMER: return "customer";
    case GNC_OWNER_VENDOR: return "vendor";
    case GNC_OWNER_JOB: return "job";
    case GNC_OWNER_EMPLOYEE: return "employee";
    default: return "unknown";
    }
}

std::string owner_label (const GncOwner* o)
{
    if (!o || !gncOwnerIsValid (o))
        return "Unknown owner";
    auto label = std::string{gncOwnerGetTypeString (o)} + " " + clean (gncOwnerGetID (o))
        + "  " + clean (gncOwnerGetName (o));
    if (gncOwnerGetType (o) == GNC_OWNER_JOB)
        label += " / " + owner_label (gncOwnerGetEndOwner (const_cast<GncOwner*> (o)));
    return label;
}

std::string doc_kind (const GncInvoice* d)
{
    if (gncInvoiceGetIsCreditNote (d)) return "credit";
    switch (gncInvoiceGetOwnerType (d))
    {
    case GNC_OWNER_CUSTOMER: return "invoice";
    case GNC_OWNER_VENDOR: return "bill";
    default: return "voucher";
    }
}

std::string doc_label (const GncInvoice* d)
{
    return std::string{gncInvoiceGetTypeString (d)} + " " + clean (gncInvoiceGetID (d));
}

std::optional<time64> doc_due (GncInvoice* d)
{
    // With no recorded due date the engine returns the posting timestamp.
    // An identical explicit timestamp is treated the same way.
    if (!gncInvoiceIsPosted (d))
        return {};
    const time64 due = gncInvoiceGetDateDue (d);
    auto tx = gncInvoiceGetPostedTxn (d);
    if (!tx || due == INT64_MAX || due == xaccTransGetDate (tx))
        return {};
    return due;
}

std::optional<Money> doc_open (GncInvoice* d)
{
    const auto splits = doc_activity (d);
    if (splits.empty ())
        return {};
    return Money{unit (splits.front ()), sum (splits)};
}

// ---------------------------------------------------------------- Rows

RowRef account_row (Account* a)
{
    auto r = std::make_shared<Row> (Kind::account);
    r->account = a;
    return r;
}

RowRef owner_row (const GncOwner* o)
{
    auto r = std::make_shared<Row> (Kind::owner);
    r->owner = o;
    return r;
}

RowRef doc_row (GncInvoice* d)
{
    auto r = std::make_shared<Row> (Kind::document);
    r->invoice = d;
    r->date = doc_date (d);
    return r;
}

RowRef posting_row (GncInvoice* d)
{
    auto tx = gncInvoiceGetPostedTxn (d);
    if (!gncInvoiceIsPosted (d) || !tx)
        throw ShellError{doc_label (d) + " has no posting transaction."};
    auto r = std::make_shared<Row> (Kind::transaction);
    r->trans = tx;
    r->date = xaccTransGetDate (tx);
    r->posting = d;
    return r;
}

RowRef split_row (Split* s, const std::string& prefix, std::optional<Money> balance,
                  bool show_value)
{
    auto r = std::make_shared<Row> (Kind::split);
    r->split = s;
    r->date = split_date (s);
    r->prefix = prefix;
    r->balance = balance;
    r->show_value = show_value;
    return r;
}

RowRef transaction_row (const std::vector<Split*>& splits, bool book_wide,
                        std::optional<Money> balance)
{
    auto tx = xaccSplitGetParent (splits.front ());
    auto r = std::make_shared<Row> (Kind::transaction);
    r->trans = tx;
    r->date = xaccTransGetDate (tx);
    r->balance = balance;
    // Book-wide net is normally zero. Show the positive side instead.
    if (book_wide)
    {
        auto total = gnc_numeric_zero ();
        for (auto s : splits)
            if (gnc_numeric_positive_p (xaccSplitGetValue (s)))
                total = add (total, xaccSplitGetValue (s));
        r->amounts = {Money{xaccTransGetCurrency (tx), total}};
    }
    else
    {
        ByCommodity totals;
        for (auto s : splits)
            totals.add_to (unit (s), xaccSplitGetAmount (s));
        r->amounts = totals.amounts ();
    }
    return r;
}

// A rebilled entry may use a different account on each document.
std::vector<RowRef> doc_lines (GncInvoice* d)
{
    auto c = gncInvoiceGetCurrency (d);
    const bool cust = gncInvoiceGetOwnerType (d) == GNC_OWNER_CUSTOMER;
    const bool cn = gncInvoiceGetIsCreditNote (d);
    auto entries = to_vector<GncEntry> (gncInvoiceGetEntries (d));
    std::stable_sort (entries.begin (), entries.end (),
                      [](auto a, auto b) { return gncEntryCompare (a, b) < 0; });
    std::vector<RowRef> rows;
    for (auto e : entries)
    {
        auto r = std::make_shared<Row> (Kind::entry);
        r->entry = e;
        r->account = cust ? gncEntryGetInvAccount (e) : gncEntryGetBillAccount (e);
        r->date = gncEntryGetDate (e);
        const auto tax = gncEntryGetDocTaxValue (e, TRUE, cust, cn);
        r->quantity = gncEntryGetDocQuantity (e, cn);
        r->price = {c, cust ? gncEntryGetInvPrice (e) : gncEntryGetBillPrice (e)};
        r->discount = {c, cust ? gncEntryGetDocDiscountValue (e, TRUE, cust, cn)
                               : gnc_numeric_zero ()};
        r->tax = {c, tax};
        r->total = {c, add (tax, gncEntryGetDocValue (e, TRUE, cust, cn))};
        rows.push_back (std::move (r));
    }
    return rows;
}

// A payment may cover several documents.
std::vector<GncInvoice*> linked_documents (Transaction* tx)
{
    std::vector<GncInvoice*> docs;
    auto include = [&](GncInvoice* d)
    {
        if (d && std::find (docs.begin (), docs.end (), d) == docs.end ())
            docs.push_back (d);
    };
    include (gncInvoiceGetInvoiceFromTxn (tx));
    for (auto s : to_vector<Split> (xaccTransGetSplitList (tx)))
        include (split_document (s));
    std::stable_sort (docs.begin (), docs.end (), document_before);
    return docs;
}

std::string transaction_link (Transaction* tx) { return clean (xaccTransGetDocLink (tx)); }

// Keep paths out of the register. The transaction view shows the full stored links.
std::string transaction_links_label (Transaction* tx)
{
    std::vector<std::string> labels;
    for (auto d : linked_documents (tx))
        labels.push_back (doc_label (d));
    if (!transaction_link (tx).empty ())
        labels.push_back (_("Doc link"));
    return join (labels, ", ");
}

// ---------------------------------------------------------------- Settlement

std::optional<time64> Settlement::paid_on () const
{
    if (status != "cash")
        return {};
    time64 latest = 0;
    for (const auto& r : allocations)
        latest = std::max (latest, r->date);
    return latest;
}

std::string settlement_state (bool credit, gnc_numeric balance,
                                     const std::vector<RowRef>& allocations)
{
    if (credit) return gnc_numeric_zero_p (balance) ? "credit-applied" : "credit-open";
    if (gnc_numeric_negative_p (balance)) return "excess";
    if (gnc_numeric_positive_p (balance)) return allocations.empty () ? "unpaid" : "partial";
    const bool cash = !allocations.empty ()
        && std::all_of (allocations.begin (), allocations.end (), [](const RowRef& r)
        {
            return r->allocation == Allocation::cash && gnc_numeric_negative_p (r->amount->value);
        });
    return cash ? "cash" : "closed";
}

// Only the splits allocated to this lot count towards settlement.
// A single bank transaction may pay several documents.
std::optional<Settlement> doc_settlement (GncInvoice* d)
{
    auto rows = doc_activity (d);
    auto tx = gncInvoiceGetPostedTxn (d);
    if (rows.empty () || !tx)
        return {};
    std::vector<Split*> posting, applied;
    for (auto s : rows)
        (xaccSplitGetParent (s) == tx ? posting : applied).push_back (s);
    if (posting.empty ())
        return {};
    auto c = unit (rows.front ());
    const auto posted = sum (posting);
    std::stable_sort (applied.begin (), applied.end (), split_newer);
    Settlement result;
    auto net = gnc_numeric_zero ();
    for (auto s : applied)
        if (!gnc_numeric_zero_p (debt (s)))
        {
            result.allocations.push_back (payment_row (s));
            net = subtract (net, debt (s));
        }
    const auto balance = subtract (posted, net);
    const auto due = doc_due (d);
    result.posted = {c, posted};
    result.applied = {c, net};
    result.balance = {c, balance};
    result.overdue = gnc_numeric_positive_p (balance) && due
        && *due < gnc_time64_get_today_start ();
    result.status = settlement_state (doc_kind (d) == "credit", balance, result.allocations);
    return result;
}

Balances owner_balances (const GncOwner* o, const OptPeriod& period, const std::string& mode)
{
    struct Total
    {
        const gnc_commodity* c;
        gnc_numeric opening{0, 1}, closing{0, 1};
        struct Line { Split* split; GncInvoice* document; gnc_numeric value; };
        std::vector<Line> lines;
    };
    const bool statement = mode == "statement";
    std::map<std::string, Total> totals;
    Balances result;
    for (auto lot : owner_lots (o))
    {
        auto d = gncInvoiceGetInvoiceFromLot (lot);
        auto c = xaccAccountGetCommodity (gnc_lot_get_account (lot));
        auto& total = totals.try_emplace (gnc_commodity_get_unique_name (c),
                                          Total{c}).first->second;
        auto amount = gnc_numeric_zero ();
        for (auto s : activity (lot))
        {
            const time64 t = split_date (s);
            if (period && t > period->last)
                continue;
            const auto value = debt (s);
            amount = add (amount, value);
            if (!statement)
                continue;
            if (period && t < period->first)
                total.opening = add (total.opening, value);
            else
                total.lines.push_back ({s, d, value});
        }
        if (mode == "balance" && !gnc_numeric_zero_p (amount))
            result.lots.push_back ({d, {c, amount}});
        total.closing = add (total.closing, amount);
    }
    for (auto& [name, total] : totals)
    {
        std::stable_sort (total.lines.begin (), total.lines.end (),
                          [](const auto& a, const auto& b)
        {
            return split_before (a.split, b.split);
        });
        Statement s{{total.c, total.opening}, {}, {total.c, total.closing}};
        auto balance = total.opening;
        for (const auto& line : total.lines)
        {
            balance = add (balance, line.value);
            auto r = std::make_shared<Row> (Kind::statement);
            r->split = line.split;
            r->date = split_date (line.split);
            r->document = line.document;
            r->allocation = allocation (line.split);
            r->amount = Money{total.c, line.value};
            r->balance = Money{total.c, balance};
            s.rows.push_back (std::move (r));
        }
        result.totals.push_back (std::move (s));
    }
    return result;
}

std::vector<RowRef> latest_payment (const GncOwner* o, const OptPeriod& p)
{
    Split* latest = nullptr;
    for (auto s : payments (o, p))
        if (allocation (s) == Allocation::cash && gnc_numeric_negative_p (debt (s))
            && (!latest || split_newer (s, latest)))
            latest = s;
    if (!latest)
        return {};
    return {payment_row (latest, debt (latest), Allocation::cash)};
}

void statement_dates (const GncOwner* o, const Visit& visit)
{
    for (auto lot : owner_lots (o))
        for (auto s : activity (lot))
            visit (split_date (s));
}

// ---------------------------------------------------------------- Directories

Business::~Business ()
{
    for (auto& [kind, owners] : m_owners)
        for (auto owner : owners)
            gncOwnerFree (owner);
}

const std::vector<GncOwner*>& Business::directory (const std::string& kind)
{
    auto it = m_owners.find (kind);
    if (it == m_owners.end ())
        it = m_owners.emplace (kind, take_vector<GncOwner> (gncBusinessGetOwnerList (
            gnc_get_current_book (), gncOwnerTypeToQofIdType (owner_type (kind)), TRUE))).first;
    return it->second;
}

const std::vector<GncInvoice*>& Business::all_documents ()
{
    if (!m_docs)
    {
        std::unique_ptr<QofQuery, decltype (&qof_query_destroy)> query{
            qof_query_create_for (GNC_ID_INVOICE), &qof_query_destroy};
        qof_query_set_book (query.get (), gnc_get_current_book ());
        m_docs = to_vector<GncInvoice> (qof_query_run (query.get ()));
    }
    return *m_docs;
}

bool Business::available (const std::string& kind)
{
    if (kind == "customer" || kind == "vendor" || kind == "job" || kind == "employee")
        return !directory (kind).empty ();
    const auto& docs = all_documents ();
    return std::any_of (docs.begin (), docs.end (),
                        [&](auto d) { return doc_kind (d) == kind; });
}

const std::vector<GncOwner*>& Business::owners (const std::string& kind)
{
    auto it = m_sorted.find (kind);
    if (it == m_sorted.end ())
    {
        auto items = directory (kind);
        std::stable_sort (items.begin (), items.end (), owner_before);
        it = m_sorted.emplace (kind, std::move (items)).first;
    }
    return it->second;
}

const std::vector<GncInvoice*>& Business::documents ()
{
    if (!m_sorted_docs)
    {
        m_sorted_docs = all_documents ();
        std::stable_sort (m_sorted_docs->begin (), m_sorted_docs->end (),
                          [](auto a, auto b) { return document_before (b, a); });
    }
    return *m_sorted_docs;
}

// ---------------------------------------------------------------- Queries

std::string ListingPlan::repr () const
{
    const auto list = "(" + join (kinds, " ") + ")";
    switch (type)
    {
    case Type::account: return "(account)";
    case Type::register_: return std::string{"(register "} + (tree ? "#t)" : "#f)");
    case Type::find: return "(find \"" + term + "\")";
    case Type::documents:
        return "(documents " + (status.empty () ? "#f" : status) + " " + list + ")";
    case Type::owner_documents: return "(owner-documents " + list + ")";
    case Type::statement: return "statement";
    case Type::balance: return "balance";
    case Type::latest_payment: return "latest-payment";
    }
    return {};
}

static std::vector<Account*> accounts_in_scope (Account* a, bool branch)
{
    std::vector<Account*> accounts{a};
    if (branch)
        for (auto child : take_vector<Account> (gnc_account_get_descendants_sorted (a)))
            accounts.push_back (child);
    return accounts;
}

std::vector<std::pair<std::string, Amounts>>
account_balances (Account* a, const OptPeriod& p, bool branch)
{
    // The engine cutoff is exclusive. Compute each endpoint once per
    // account, including accounts without movement during the period.
    ByCommodity current, opening, change, closing;
    for (auto acc : accounts_in_scope (a, branch))
    {
        auto c = xaccAccountGetCommodity (acc);
        if (!p)
        {
            current.add_to (c, xaccAccountGetBalance (acc));
            continue;
        }
        const auto before = xaccAccountGetBalanceAsOfDate (acc, p->first);
        const auto after = xaccAccountGetBalanceAsOfDate (acc, p->last + 1);
        opening.add_to (c, before);
        change.add_to (c, subtract (after, before));
        closing.add_to (c, after);
    }
    if (!p)
        return {{"Balance", current.amounts ()}};
    return {{"Opening balance", opening.amounts ()},
            {"Net change", change.amounts ()},
            {"Closing balance", closing.amounts ()}};
}

// The same filter drives date navigation, register rows and grouped results.
// Return ordered engine references and a constructor for the requested rows.
// Date-only scans never allocate rows or build transaction groups.
Listing account_list (Account* a, bool branch, const OptPeriod& p, const std::string& needle,
                      bool register_, const Visit* visit)
{
    const auto accounts = accounts_in_scope (a, branch);
    const bool single = !visit && needle.empty () && accounts.size () == 1;
    auto commodity = single ? xaccAccountGetCommodity (a) : nullptr;
    auto balance = [single, commodity](const Split* s) -> std::optional<Money>
    {
        if (!single) return {};
        return Money{commodity, xaccSplitGetBalance (s)};
    };
    std::vector<Split*> splits;
    std::unordered_map<Transaction*, std::vector<Split*>> groups;
    for (auto acc : accounts)
        for (auto s : xaccAccountGetSplits (acc))
        {
            auto tx = xaccSplitGetParent (s);
            const time64 date = xaccTransGetDate (tx);
            if (!within (date, p)
                || (!needle.empty ()
                    && !contains_ci (clean (xaccTransGetDescription (tx)), needle)))
                continue;
            if (visit)
                (*visit) (date);
            else if (register_)
                splits.push_back (s);
            else
                groups[tx].push_back (s);
        }
    Listing result;
    if (visit)
        return result;
    if (register_)
    {
        const bool value = !single || std::any_of (splits.begin (), splits.end (), [&](Split* s)
        {
            return !gnc_numeric_equal (xaccSplitGetAmount (s), xaccSplitGetValue (s))
                || !gnc_commodity_equiv (commodity,
                                         xaccTransGetCurrency (xaccSplitGetParent (s)));
        });
        std::stable_sort (splits.begin (), splits.end (), split_before);
        for (auto s : splits)
            result.items.push_back (std::make_shared<SplitItem> (s));
        result.build = [balance, value](const Ref& item) -> Ref
        {
            auto s = static_cast<const SplitItem&> (*item).split;
            return split_row (s, "", balance (s), value);
        };
        return result;
    }
    const bool book_wide = xaccAccountGetType (a) == ACCT_TYPE_ROOT;
    std::vector<std::pair<Transaction*, std::vector<Split*>>> ordered{groups.begin (),
                                                                     groups.end ()};
    std::sort (ordered.begin (), ordered.end (), [](const auto& x, const auto& y)
    {
        return xaccTransOrder (x.first, y.first) < 0;
    });
    for (auto& group : ordered)
        result.items.push_back (std::make_shared<GroupItem> (std::move (group.second)));
    // Splits are collected in account order, so the last one carries
    // the balance after the whole transaction.
    result.build = [balance, book_wide](const Ref& item) -> Ref
    {
        const auto& ss = static_cast<const GroupItem&> (*item).splits;
        return transaction_row (ss, book_wide, balance (ss.back ()));
    };
    return result;
}

std::vector<Ref> account_matches (Account* root, Account* local, const std::string& name)
{
    std::vector<Ref> result;
    if (local)
        for (auto a : take_vector<Account> (gnc_account_get_children_sorted (local)))
            if (equal_ci (name, xaccAccountGetName (a)))
                result.push_back (account_row (a));
    if (!result.empty ())
        return result;
    const auto accounts = take_vector<Account> (gnc_account_get_descendants_sorted (root));
    auto select = [&](bool (*test) (std::string_view, std::string_view))
    {
        for (auto a : accounts)
            if (test (account_path (a), name) || test (clean (xaccAccountGetName (a)), name))
                result.push_back (account_row (a));
    };
    select (equal_ci);
    if (result.empty ())
        select (contains_ci);
    return result;
}

Refs business_list (Business& business, const GncOwner* owner, const ListingPlan& plan,
                    const OptPeriod& period, const Visit* visit, int& skipped)
{
    const auto& kinds = plan.kinds;
    const auto& qualifier = plan.status;
    const time64 today = gnc_time64_get_today_start ();
    time64 week = 0;
    if (qualifier == "week")
    {
        DateSpec spec;
        spec.type = DateSpec::Type::this_;
        spec.unit = Unit::week;
        week = shell_period (spec)->first;
    }
    skipped = 0;
    auto wanted = [&](GncInvoice* d)
    {
        if (std::find (kinds.begin (), kinds.end (), doc_kind (d)) == kinds.end ()
            || !belongs (owner, gncInvoiceGetOwner (d)) || !within (doc_date (d), period))
            return false;
        if (qualifier.empty ()) return true;
        if (qualifier == "draft") return !gncInvoiceIsPosted (d);
        if (qualifier == "posted") return !!gncInvoiceIsPosted (d);
        if (!gncInvoiceIsPosted (d)) return false;
        const auto rows = doc_activity (d);
        const auto due = doc_due (d);
        if (rows.empty ())
        {
            ++skipped;
            return false;
        }
        const auto total = sum (rows);
        if (qualifier == "paid") return !!gnc_numeric_zero_p (total);
        if (!gnc_numeric_positive_p (total)) return false;
        if (qualifier == "open") return true;
        if (!due)
        {
            ++skipped;
            return false;
        }
        if (qualifier == "overdue") return *due < today;
        return *due >= week && *due < shift_day (week, 7);
    };
    const bool with_payments = std::find (kinds.begin (), kinds.end (), "payment") != kinds.end ();
    Refs docs;
    if (visit)
    {
        for (auto d : business.documents ())
            if (wanted (d))
                (*visit) (doc_date (d));
        if (with_payments)
            for (auto s : payments (owner, period))
                (*visit) (split_date (s));
        skipped = 0;
        return docs;
    }
    // Ascending, because documents() is newest first.
    const auto& all = business.documents ();
    for (auto it = all.rbegin (); it != all.rend (); ++it)
        if (wanted (*it))
            docs.push_back (doc_row (*it));
    Refs pay;
    if (with_payments)
    {
        auto splits = payments (owner, period);
        const bool only = kinds.size () == 1;
        std::stable_sort (splits.begin (), splits.end (), only ? split_newer : split_before);
        for (auto s : splits)
            pay.push_back (payment_row (s));
    }
    if (docs.empty ())
        return pay;
    // Mixed timelines need both inputs ascending, with documents first
    // on equal timestamps.
    Refs merged;
    std::merge (docs.begin (), docs.end (), pay.begin (), pay.end (), std::back_inserter (merged),
                [](const Ref& a, const Ref& b) { return as_row (*a).date < as_row (*b).date; });
    return merged;
}
}
