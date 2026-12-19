// SPDX-License-Identifier: GPL-2.0-or-later
// Adapts an open book to the generic shell.
#pragma once

#include "shell-core.hpp"

#include <config.h>
#include <glib.h>
#include <glib/gi18n.h>

#include <initializer_list>
#include <memory>
#include <unordered_map>

#include "Account.h"
#include "Split.h"
#include "Transaction.h"
#include "gnc-commodity.h"
#include "gnc-date.h"
#include "gnc-lot.h"
#include "gncEntry.h"
#include "gncInvoice.h"
#include "gncOwner.h"

namespace gnc::shell
{
/** Run the shell on the current session's book until end of input. */
void run_book_shell ();

namespace book
{
/** Replace each ~a in a translatable message, preserving existing msgids. */
std::string fill (const char* message, std::initializer_list<std::string> args);

// ---------------------------------------------------------------- Dates

struct Period
{
    time64 first, last;         // inclusive local boundaries
    bool operator== (const Period& o) const { return first == o.first && last == o.last; }
};
using OptPeriod = std::optional<Period>;

enum class Unit { day, week, month, quarter, year };

struct DateSpec
{
    enum class Type
    {
        none, all, today, yesterday, span, calendar, month, this_, last,
        automatic, latest, inherit, step, skip
    };
    Type type = Type::none;
    Unit unit = Unit::month;
    int n = 1;                              // count or direction
    int y = 0, m = 0, d = 0;                // span start or calendar month
    std::optional<std::array<int, 3>> end;  // span end
    std::string repr () const;
};

/** The displayed period moves. Its anchor determines the original stride. */
struct DateWindow
{
    Period period, anchor;
};
using DateWindowRef = std::shared_ptr<const DateWindow>;

std::string shell_date (time64 t);
std::string shell_range (const Period& p);
OptPeriod shell_period (const DateSpec& spec, time64 now = gnc_time (nullptr));
Period calendar_period (Unit unit, time64 t);
Period adjacent_period (const Period& p, int direction, const Period& original,
                        std::optional<time64> target = {});
time64 shift_day (time64 t, int n);
inline bool within (time64 t, const OptPeriod& p) { return !p || (p->first <= t && t <= p->last); }

using Visit = std::function<void (time64)>;
using Activity = std::function<const std::vector<time64>& ()>;
DateWindowRef listing_window (const DateSpec& spec, const DateWindowRef& previous,
                              const Activity& activity);

// ---------------------------------------------------------------- Rows

enum class Kind { book, account, owner, transaction, document, split, payment, entry, statement };
const char* kind_name (Kind kind);

struct Money
{
    const gnc_commodity* commodity = nullptr;
    gnc_numeric value{0, 1};
};
using Amounts = std::vector<Money>;

enum class Allocation { posting, offset, cash, other };

/** References into the open book. Amounts stay exact until display. */
struct Row final : Item
{
    Kind kind;
    Account* account = nullptr;         // also an entry's account
    Split* split = nullptr;             // split, payment and statement rows
    Transaction* trans = nullptr;
    GncInvoice* invoice = nullptr;
    const GncOwner* owner = nullptr;
    GncEntry* entry = nullptr;
    time64 date = 0;

    std::string prefix;
    std::optional<Money> balance, amount;
    bool show_value = false;
    Amounts amounts;
    GncInvoice* posting = nullptr;      // a transaction opened from its document
    Allocation allocation = Allocation::other;
    GncInvoice* document = nullptr;     // statement rows
    gnc_numeric quantity{0, 1};
    Money price, discount, tax, total;

    explicit Row (Kind k) : kind{k} {}
};
using RowRef = std::shared_ptr<const Row>;
inline const Row& as_row (const Item& item) { return dynamic_cast<const Row&> (item); }

/* Unbuilt rows. */
struct SplitItem final : Item
{
    Split* split;
    explicit SplitItem (Split* s) : split{s} {}
};
struct GroupItem final : Item
{
    std::vector<Split*> splits;
    explicit GroupItem (std::vector<Split*> s) : splits{std::move (s)} {}
};
Kind item_kind_of (const Item& item);

// ---------------------------------------------------------------- Business

template <typename T> std::vector<T*> to_vector (const GList* list)
{
    std::vector<T*> result;
    for (auto node = list; node; node = node->next)
        result.push_back (static_cast<T*> (node->data));
    return result;
}
/** Take ownership of a list container, not of its elements. */
template <typename T> std::vector<T*> take_vector (GList* list)
{
    std::unique_ptr<GList, decltype (&g_list_free)> owned{list, &g_list_free};
    return to_vector<T> (list);
}

std::string account_path (const Account* a);
std::string money (const gnc_commodity* c, gnc_numeric n);
inline std::string money (const Money& m) { return money (m.commodity, m.value); }
gnc_numeric add (gnc_numeric a, gnc_numeric b);
gnc_numeric subtract (gnc_numeric a, gnc_numeric b);

std::string owner_kind (const GncOwner* o);
std::string owner_label (const GncOwner* o);
std::string doc_kind (const GncInvoice* d);
std::string doc_label (const GncInvoice* d);
std::optional<time64> doc_due (GncInvoice* d);
std::optional<Money> doc_open (GncInvoice* d);

RowRef account_row (Account* a);
RowRef owner_row (const GncOwner* o);
RowRef doc_row (GncInvoice* d);
RowRef posting_row (GncInvoice* d);
RowRef split_row (Split* s, const std::string& prefix = {},
                  std::optional<Money> balance = {}, bool show_value = true);
RowRef transaction_row (const std::vector<Split*>& splits, bool book_wide = false,
                        std::optional<Money> balance = {});
std::vector<RowRef> doc_lines (GncInvoice* d);
std::vector<GncInvoice*> linked_documents (Transaction* tx);
std::string transaction_link (Transaction* tx);
std::string transaction_links_label (Transaction* tx);

struct Settlement
{
    Money posted, applied, balance;
    std::vector<RowRef> allocations;
    bool overdue = false;
    std::string status;
    std::optional<time64> paid_on () const;
};
std::optional<Settlement> doc_settlement (GncInvoice* d);
std::string settlement_state (bool credit, gnc_numeric balance,
                              const std::vector<RowRef>& allocations);

struct Lot
{
    GncInvoice* document;       // may be null
    Money amount;
};
struct Statement
{
    Money opening;
    std::vector<RowRef> rows;
    Money closing;
};
struct Balances
{
    std::vector<Lot> lots;
    std::vector<Statement> totals;
};
Balances owner_balances (const GncOwner* o, const OptPeriod& period, const std::string& mode);
std::vector<RowRef> latest_payment (const GncOwner* o, const OptPeriod& p);
void statement_dates (const GncOwner* o, const Visit& visit);

/** Owner and document directories. Checking the menu must not sort them all. */
class Business
{
public:
    Business () = default;
    Business (const Business&) = delete;
    Business& operator= (const Business&) = delete;
    ~Business ();
    bool available (const std::string& kind);
    const std::vector<GncOwner*>& owners (const std::string& kind);
    const std::vector<GncInvoice*>& documents ();
private:
    const std::vector<GncOwner*>& directory (const std::string& kind);
    const std::vector<GncInvoice*>& all_documents ();
    std::unordered_map<std::string, std::vector<GncOwner*>> m_owners, m_sorted;
    std::optional<std::vector<GncInvoice*>> m_docs, m_sorted_docs;
};

// ---------------------------------------------------------------- Queries

struct ListingPlan final : Plan_data
{
    enum class Type
    {
        account, register_, find, documents, owner_documents, statement, balance, latest_payment
    };
    Type type;
    bool tree = false;
    std::string term, status;           // status empty: any
    std::vector<std::string> kinds;
    explicit ListingPlan (Type t) : type{t} {}
    std::string repr () const override;
};
using ListingRef = std::shared_ptr<const ListingPlan>;

struct Listing
{
    Refs items;
    Open build;                 // empty: items are rows
};
Listing account_list (Account* a, bool branch, const OptPeriod& p, const std::string& needle,
                      bool register_, const Visit* visit);
std::vector<std::pair<std::string, Amounts>>
account_balances (Account* a, const OptPeriod& p, bool branch);
std::vector<Ref> account_matches (Account* root, Account* local, const std::string& name);
/** Returns the rows, or only visits their dates. */
Refs business_list (Business& business, const GncOwner* owner, const ListingPlan& plan,
                    const OptPeriod& period, const Visit* visit, int& skipped);

// ---------------------------------------------------------------- Rendering

std::string allocation_label (Allocation a);
std::string lot_label (const GncInvoice* d);
std::vector<std::string> format_amounts (const Amounts& amounts);
std::vector<Column> columns_for (Kind kind, bool grid = false);
/** Columns for a grid of split rows as seen from within their transaction. */
std::vector<Column> split_columns ();
Line statement_edge (const std::string& label, const Money& total);
bool tabular (const Row& r);
std::string row_label (const Row& r);

/** Returns the right edge of the last numeric column, when it has one. */
std::optional<int> numbered (const Refs& items, int first, const std::string& empty = {},
                             const std::function<bool (Split*)>& origin = {});
using Total = std::function<void (const std::string&, const std::string&)>;
void render_settlement (const Settlement& s, const Total& total);
void render_owner (const GncOwner* owner, const OptPeriod& period, const std::string& mode);

void date_banner (const OptPeriod& p, bool explicit_);
Ref open_payment (const Ref& r);
Refs children (Account* a);
FramePtr simple_frame (Ref room, Refs items, const std::string& empty);

/** One listing's distinct timestamps, kept per read-only session. */
class ActivityIndex
{
public:
    const std::vector<time64>& get (const Item* source, const std::string& filters,
                                    time64 today, const std::function<void (const Visit&)>& scan);
private:
    const Item* m_room = nullptr;
    std::string m_plan;
    time64 m_day = 0;
    std::optional<std::vector<time64>> m_dates;
};

std::string listing_default (ListingPlan::Type type, bool interactive);
FramePtr listing_frame (const FramePtr& frame, const ListingRef& plan,
                        const std::optional<DateSpec>& request, Business& business,
                        ActivityIndex& index);

// ---------------------------------------------------------------- Commands

extern const std::vector<std::string> statuses;

/* Payloads of application plans. */
struct FindCmd { std::string term; };
struct RegisterCmd { DateSpec spec; bool tree; };
struct ChildrenCmd {};
struct AccountsCmd {};
struct OwnersCmd { std::string kind; };
struct EndOwnerCmd {};
struct QueryCmd { ListingPlan subject; DateSpec spec; };

Commands commands (Kind kind, const std::string& owner, const std::vector<Link>& links,
                   bool history, bool sibling, const std::string& period_mode,
                   const std::function<bool (const std::string&)>& available);
bool command_dated (const Command& e);
bool command_documents (const Command& e);
void period_help (const std::string& prefix);
void status_help ();

// ---------------------------------------------------------------- Views

const GncOwner* focus_owner (const Row& room);
std::string focus_key (const Row& room);
std::string focus_title (const Row& room);
Ref focus_up (const Row& room, const Frame* parent, const Ref& home);
Contents focus_contents (const Ref& room, const Frame* parent);
std::vector<Link> focus_links (const Row& room);
void describe_focus (const Row& room, const std::string& mode, const Item* source);
std::string transaction_title (Transaction* tx);
}
}
