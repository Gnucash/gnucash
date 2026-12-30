/* SPDX-License-Identifier: GPL-2.0-or-later */
#include <config.h>

#include <gtk/gtk.h>
#include <glib/gi18n.h>

#include <libguile.h>

#include <algorithm>
#include <functional>
#include <memory>

#include "gnc-command-palette.h"
#include "gnc-command-palette-match.hpp"
#include "gnc-command-palette-context.hpp"

#include "Account.h"
#include "Account.hpp"
#include "Query.h"
#include "SX-book.h"
#include "gnc-budget.h"
#include "gnc-guile-utils.h"
#include "gnc-plugin-page-budget.h"
#include "gnc-split-reg.h"
#include "gnc-plugin-page-report.h"
#include "gnc-engine.h"
#include "gnc-ledger-display.h"
#include "gnc-main-window.h"
#include "gnc-plugin-page-register.h"
#include "gnc-ui-util.h"
#include "gncCustomer.h"
#include "gncEmployee.h"
#include "gncInvoice.h"
#include "gncJob.h"
#include "gncOwner.h"
#include "gncVendor.h"

extern "C"
{
#include "dialog-customer.h"
#include "dialog-employee.h"
#include "dialog-invoice.h"
#include "dialog-doclink.h"
#include "dialog-job.h"
#include "dialog-sx-editor.h"
#include "dialog-vendor.h"
}

using gnc::palette::Candidate;
using gnc::palette::Kind;
using gnc::palette::Target;

namespace
{
constexpr std::size_t max_results = 50;

/* What a row does. A row with no action is a heading or a hint. */
using Action = std::function<void()>;

struct Row
{
    Action run;
    std::string complete; /* what Tab, or Space on an empty entry, types */
    std::string summary;  /* what Enter does */
};

struct Palette
{
    GtkWindow* parent;
    GtkWidget* window;
    GtkEntry* entry;
    GtkListBox* list;
    GtkLabel* summary;
    std::vector<Candidate> candidates;
    std::vector<GncGUID> guids;       /* parallel to candidates */
    std::vector<std::string> reports; /* template GUIDs of report candidates */
    gnc::palette::Context context;
    std::vector<Row> rows;
    int choosing = -1;                /* a context link with several targets */

    void add (Kind kind, const GncGUID* guid, std::string name, std::string detail)
    {
        candidates.push_back ({kind, std::move (name), std::move (detail)});
        guids.push_back (*guid);
        reports.emplace_back ();
    }
};

const char* kind_label (Kind kind)
{
    switch (kind)
    {
    case Kind::account:  return _("Account");
    case Kind::invoice:  return _("Invoice");
    case Kind::bill:     return _("Bill");
    case Kind::voucher:  return _("Voucher");
    case Kind::customer: return _("Customer");
    case Kind::vendor:   return _("Vendor");
    case Kind::employee: return _("Employee");
    case Kind::job:      return _("Job");
    case Kind::find:     return _("Find");
    case Kind::budget:   return _("Budget");
    case Kind::scheduled: return _("Scheduled");
    case Kind::report:   return _("Report");
    case Kind::saved_report: return _("Saved");
    }
    return "";
}

const char* verb_help (Kind kind)
{
    switch (kind)
    {
    case Kind::account:  return _("Open an account register");
    case Kind::invoice:  return _("Open a customer invoice");
    case Kind::bill:     return _("Open a vendor bill");
    case Kind::voucher:  return _("Open an employee voucher");
    case Kind::customer: return _("List a customer's invoices");
    case Kind::vendor:   return _("List a vendor's bills");
    case Kind::employee: return _("List an employee's vouchers");
    case Kind::job:      return _("List a job's documents");
    case Kind::find:     return _("Search transaction descriptions");
    case Kind::budget:   return _("Open a budget");
    case Kind::scheduled: return _("Edit a scheduled transaction");
    case Kind::report:   return _("Run a report");
    case Kind::saved_report: return _("Run a saved report configuration");
    }
    return "";
}

std::string str (const char* s) { return s ? s : ""; }

void collect_invoice (QofInstance* instance, gpointer data)
{
    auto palette = static_cast<Palette*> (data);
    auto invoice = GNC_INVOICE (instance);
    auto owner = const_cast<GncOwner*> (gncInvoiceGetOwner (invoice));
    auto kind = Kind::invoice;
    switch (gncOwnerGetType (gncOwnerGetEndOwner (owner)))
    {
    case GNC_OWNER_VENDOR:   kind = Kind::bill; break;
    case GNC_OWNER_EMPLOYEE: kind = Kind::voucher; break;
    default: break;
    }
    palette->add (kind, qof_instance_get_guid (instance),
                  str (gncInvoiceGetID (invoice)), str (gncOwnerGetName (owner)));
}

/* Reports live in Scheme. Saved configurations are listed separately. */
void collect_reports (Palette& palette)
{
    auto all = scm_c_eval_string ("gnc:all-report-template-guids");
    auto custom = scm_c_eval_string ("gnc:custom-report-template-guids");
    auto find = scm_c_eval_string ("gnc:find-report-template");
    auto in_menu = scm_c_eval_string ("gnc:report-template-in-menu?");
    auto menu_name = scm_c_eval_string ("gnc:report-template-menu-name/report-guid");

    auto saved = scm_call_0 (custom);
    for (auto list = scm_call_0 (all); scm_is_pair (list); list = scm_cdr (list))
    {
        auto guid = scm_car (list);
        const bool is_saved = scm_is_true (scm_member (guid, saved));
        if (!is_saved)
        {
            auto report = scm_call_1 (find, guid);
            if (scm_is_false (report) || scm_is_false (scm_call_1 (in_menu, report)))
                continue;
        }
        auto name = scm_call_2 (menu_name, guid, SCM_BOOL_F);
        if (!scm_is_string (name))
            continue;
        auto name_str = gnc_scm_to_utf8_string (name);
        auto guid_str = gnc_scm_to_utf8_string (guid);
        palette.candidates.push_back ({is_saved ? Kind::saved_report : Kind::report,
                                       is_saved ? name_str : _(name_str), ""});
        palette.guids.push_back (*guid_null ());
        palette.reports.emplace_back (guid_str);
        g_free (name_str);
        g_free (guid_str);
    }
}

void collect (Palette& palette)
{
    auto book = gnc_get_current_book ();

    gnc_account_foreach_descendant (gnc_book_get_root_account (book), [&](auto account)
    {
        auto name = gnc_account_get_full_name (account);
        palette.add (Kind::account, xaccAccountGetGUID (account), name,
                     str (xaccAccountGetDescription (account)));
        g_free (name);
    });

    qof_object_foreach (GNC_ID_INVOICE, book, collect_invoice, &palette);

    qof_collection_foreach (qof_book_get_collection (book, GNC_ID_BUDGET),
                            [](QofInstance* i, gpointer p)
    {
        auto budget = GNC_BUDGET (i);
        static_cast<Palette*> (p)->add (Kind::budget, qof_instance_get_guid (i),
                                        str (gnc_budget_get_name (budget)),
                                        str (gnc_budget_get_description (budget)));
    }, &palette);
    for (auto node = gnc_book_get_schedxactions (book)->sx_list; node; node = node->next)
    {
        auto sx = static_cast<SchedXaction*> (node->data);
        palette.add (Kind::scheduled, qof_instance_get_guid (sx),
                     str (xaccSchedXactionGetName (sx)), "");
    }
    collect_reports (palette);

    qof_object_foreach (GNC_ID_CUSTOMER, book, [](QofInstance* i, gpointer p)
    {
        auto x = reinterpret_cast<GncCustomer*> (i);
        static_cast<Palette*> (p)->add (Kind::customer, qof_instance_get_guid (i),
                                        str (gncCustomerGetName (x)),
                                        str (gncCustomerGetID (x)));
    }, &palette);
    qof_object_foreach (GNC_ID_VENDOR, book, [](QofInstance* i, gpointer p)
    {
        auto x = reinterpret_cast<GncVendor*> (i);
        static_cast<Palette*> (p)->add (Kind::vendor, qof_instance_get_guid (i),
                                        str (gncVendorGetName (x)),
                                        str (gncVendorGetID (x)));
    }, &palette);
    qof_object_foreach (GNC_ID_EMPLOYEE, book, [](QofInstance* i, gpointer p)
    {
        auto x = reinterpret_cast<GncEmployee*> (i);
        static_cast<Palette*> (p)->add (Kind::employee, qof_instance_get_guid (i),
                                        str (gncEmployeeGetName (x)),
                                        str (gncEmployeeGetID (x)));
    }, &palette);
    qof_object_foreach (GNC_ID_JOB, book, [](QofInstance* i, gpointer p)
    {
        auto x = reinterpret_cast<GncJob*> (i);
        static_cast<Palette*> (p)->add (Kind::job, qof_instance_get_guid (i),
                                        str (gncJobGetName (x)),
                                        str (gncJobGetID (x)));
    }, &palette);
}

void add_row (Palette& palette, const char* label, const std::string& name,
              const std::string& detail)
{
    auto box = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 12);
    auto type = gtk_label_new (label);
    gtk_label_set_xalign (GTK_LABEL (type), 0.0);
    gtk_label_set_width_chars (GTK_LABEL (type), 10);
    gtk_style_context_add_class (gtk_widget_get_style_context (type), "dim-label");
    auto title = gtk_label_new (name.c_str ());
    gtk_label_set_xalign (GTK_LABEL (title), 0.0);
    gtk_label_set_ellipsize (GTK_LABEL (title), PANGO_ELLIPSIZE_MIDDLE);
    auto extra = gtk_label_new (detail.c_str ());
    gtk_label_set_ellipsize (GTK_LABEL (extra), PANGO_ELLIPSIZE_END);
    gtk_style_context_add_class (gtk_widget_get_style_context (extra), "dim-label");
    gtk_box_pack_start (GTK_BOX (box), type, FALSE, FALSE, 6);
    gtk_box_pack_start (GTK_BOX (box), title, TRUE, TRUE, 0);
    gtk_box_pack_end (GTK_BOX (box), extra, FALSE, FALSE, 6);
    gtk_widget_set_margin_top (box, 4);
    gtk_widget_set_margin_bottom (box, 4);
    gtk_list_box_insert (palette.list, box, -1);
}

void open_page (GtkWindow* window, GncPluginPage* page)
{
    gnc_main_window_open_page (GNC_MAIN_WINDOW (window), page);
}

void find_transactions (GtkWindow* window, const std::string& text)
{
    auto book = gnc_get_current_book ();
    auto query = qof_query_create_for (GNC_ID_SPLIT);
    qof_query_set_book (query, book);
    xaccQueryAddDescriptionMatch (query, text.c_str (), FALSE, FALSE,
                                  QOF_COMPARE_CONTAINS, QOF_QUERY_AND);
    /* Leave out scheduled transaction templates. */
    auto templates = gnc_account_get_descendants (gnc_book_get_template_root (book));
    if (templates)
        xaccQueryAddAccountMatch (query, templates, QOF_GUID_MATCH_NONE, QOF_QUERY_AND);
    g_list_free (templates);

    auto ledger = gnc_ledger_display_query (query, SEARCH_LEDGER, REG_STYLE_JOURNAL);
    qof_query_destroy (query);
    open_page (window, gnc_plugin_page_register_new_ledger (ledger));
}

void edit_scheduled (GtkWindow* window, const GncGUID& guid)
{
    auto book = gnc_get_current_book ();
    for (auto node = gnc_book_get_schedxactions (book)->sx_list; node; node = node->next)
    {
        auto sx = static_cast<SchedXaction*> (node->data);
        if (guid_equal (qof_instance_get_guid (sx), &guid))
        {
            gnc_ui_scheduled_xaction_editor_dialog_create (window, sx, FALSE);
            return;
        }
    }
}

void run_report (GtkWindow* window, const std::string& guid)
{
    auto make_report = scm_c_eval_string ("gnc:make-report");
    auto id = scm_call_1 (make_report, scm_from_utf8_string (guid.c_str ()));
    if (scm_is_integer (id))
        gnc_main_window_open_report (scm_to_int (id), GNC_MAIN_WINDOW (window));
}

/* Open the split's account register and move the cursor to it. */
void jump_to_split (GtkWindow* window, const GncGUID& guid)
{
    auto split = xaccSplitLookup (&guid, gnc_get_current_book ());
    if (!split || !xaccSplitGetAccount (split))
        return;
    auto page = gnc_plugin_page_register_new (xaccSplitGetAccount (split), FALSE);
    open_page (window, page);
    auto gsr = gnc_plugin_page_register_get_gsr (page);
    gnc_split_reg_raise (gsr);
    if (gnc_split_reg_clear_filter_for_split (gsr, split))
        gnc_plugin_page_register_clear_current_filter (page);
    gnc_split_reg_jump_to_split (gsr, split);
}

/* An owner opens the list of its documents. */
void open_candidate (GtkWindow* window, Kind kind, const GncGUID& guid,
                    bool subaccounts = false)
{
    auto book = gnc_get_current_book ();
    GncOwner owner;
    switch (kind)
    {
    case Kind::account:
        if (auto account = xaccAccountLookup (&guid, book))
            open_page (window, gnc_plugin_page_register_new (account, subaccounts));
        return;
    case Kind::invoice:
    case Kind::bill:
    case Kind::voucher:
        if (auto invoice = gncInvoiceLookup (book, &guid))
            gnc_ui_invoice_edit (window, invoice);
        return;
    case Kind::customer:
        if (auto x = gncCustomerLookup (book, &guid))
        {
            gncOwnerInitCustomer (&owner, x);
            break;
        }
        return;
    case Kind::vendor:
        if (auto x = gncVendorLookup (book, &guid))
        {
            gncOwnerInitVendor (&owner, x);
            break;
        }
        return;
    case Kind::employee:
        if (auto x = gncEmployeeLookup (book, &guid))
        {
            gncOwnerInitEmployee (&owner, x);
            break;
        }
        return;
    case Kind::job:
        if (auto x = gncJobLookup (book, &guid))
        {
            gncOwnerInitJob (&owner, x);
            break;
        }
        return;
    case Kind::budget:
        if (auto budget = gnc_budget_lookup (&guid, book))
            open_page (window, gnc_plugin_page_budget_new (budget));
        return;
    case Kind::scheduled:
        edit_scheduled (window, guid);
        return;
    case Kind::report:
    case Kind::saved_report:
    case Kind::find:
        return;
    }
    /* The owner's documents, as listed by the Find Invoice window. */
    gnc_invoice_search (window, nullptr, &owner, book);
}

void edit_owner (GtkWindow* window, GncOwnerType type, const GncGUID& guid)
{
    auto book = gnc_get_current_book ();
    switch (type)
    {
    case GNC_OWNER_CUSTOMER:
        if (auto x = gncCustomerLookup (book, &guid))
            gnc_ui_customer_edit (window, x);
        return;
    case GNC_OWNER_VENDOR:
        if (auto x = gncVendorLookup (book, &guid))
            gnc_ui_vendor_edit (window, x);
        return;
    case GNC_OWNER_EMPLOYEE:
        if (auto x = gncEmployeeLookup (book, &guid))
            gnc_ui_employee_edit (window, x);
        return;
    case GNC_OWNER_JOB:
        if (auto x = gncJobLookup (book, &guid))
            gnc_ui_job_edit (window, x);
        return;
    default:
        return;
    }
}

std::string format (const char* pattern, const std::string& name)
{
    auto text = g_strdup_printf (pattern, name.c_str ());
    std::string result{text};
    g_free (text);
    return result;
}

/* Describe open_candidate() and run_report(). */
std::string describe (Kind kind, const std::string& name)
{
    switch (kind)
    {
    case Kind::account:   return format (_("Open the register of %s"), name);
    case Kind::invoice:   return format (_("Open invoice %s"), name);
    case Kind::bill:      return format (_("Open bill %s"), name);
    case Kind::voucher:   return format (_("Open voucher %s"), name);
    case Kind::customer:  return format (_("List the invoices of %s"), name);
    case Kind::vendor:    return format (_("List the bills of %s"), name);
    case Kind::employee:  return format (_("List the vouchers of %s"), name);
    case Kind::job:       return format (_("List the documents of job %s"), name);
    case Kind::budget:    return format (_("Open budget %s"), name);
    case Kind::scheduled: return format (_("Edit scheduled transaction %s"), name);
    case Kind::report:    return format (_("Run the report %s"), name);
    case Kind::saved_report:
        return format (_("Run the saved report %s"), name);
    case Kind::find:
        return format (_("Search transaction descriptions for “%s”"), name);
    }
    return {};
}

/* Describe follow(). */
std::string describe (const Target& target)
{
    using Type = Target::Type;
    switch (target.type)
    {
    case Type::account:
        return target.subaccounts
            ? format (_("Open the register of %s and its subaccounts"), target.name)
            : describe (Kind::account, target.name);
    case Type::split:
    {
        auto text = g_strdup_printf (_("Go to the entry in %s (%s)"),
                                     target.name.c_str (), target.detail.c_str ());
        std::string result{text};
        g_free (text);
        return result;
    }
    case Type::invoice:   return describe (Kind::invoice, target.name);
    case Type::scheduled: return describe (Kind::scheduled, target.name);
    case Type::uri:
        return format (_("Open the linked document %s"), target.name);
    case Type::edit_owner:
        return format (_("Edit %s"), target.name);
    case Type::owner:
        return format (_("List the documents of %s"), target.name);
    }
    return {};
}

void update_summary (Palette& palette)
{
    auto row = gtk_list_box_get_selected_row (palette.list);
    const auto index = row ? gtk_list_box_row_get_index (row) : -1;
    std::string text;
    if (index >= 0 && static_cast<std::size_t> (index) < palette.rows.size ()
        && !palette.rows[index].summary.empty ())
        text = format (_("Enter: %s"), palette.rows[index].summary);
    gtk_label_set_text (palette.summary, text.c_str ());
}

void follow (GtkWindow* window, const Target& target)
{
    using Type = Target::Type;
    switch (target.type)
    {
    case Type::account:
        open_candidate (window, Kind::account, target.guid, target.subaccounts);
        return;
    case Type::split:
        jump_to_split (window, target.guid);
        return;
    case Type::invoice:
        open_candidate (window, Kind::invoice, target.guid);
        return;
    case Type::scheduled:
        edit_scheduled (window, target.guid);
        return;
    case Type::uri:
        gnc_doclink_open_uri (window, target.uri.c_str ());
        return;
    case Type::edit_owner:
        edit_owner (window, target.owner_type, target.guid);
        return;
    case Type::owner:
    {
        auto kind = Kind::customer;
        if (target.owner_type == GNC_OWNER_VENDOR)
            kind = Kind::vendor;
        else if (target.owner_type == GNC_OWNER_EMPLOYEE)
            kind = Kind::employee;
        else if (target.owner_type == GNC_OWNER_JOB)
            kind = Kind::job;
        open_candidate (window, kind, target.guid);
        return;
    }
    }
}

/* Close the palette, then act. The action must own what it uses, as
 * closing frees the palette. */
Action closing (Palette& palette, std::function<void(GtkWindow*)> act)
{
    return [&palette, act = std::move (act)]
    {
        auto parent = palette.parent;
        auto copy = act;
        gtk_widget_destroy (palette.window);
        copy (parent);
    };
}

/* Select the first actionable row at or after index, stepping by step. */
void select_row (Palette& palette, int index, int step = 1)
{
    const auto size = static_cast<int> (palette.rows.size ());
    while (index >= 0 && index < size && !palette.rows[index].run)
        index += step;
    auto row = gtk_list_box_get_row_at_index (palette.list, index);
    if (!row)
        return;
    gtk_list_box_select_row (palette.list, row);
    /* Scroll to the row without taking the focus from the entry. */
    auto adjustment = gtk_list_box_get_adjustment (palette.list);
    GtkAllocation area;
    gtk_widget_get_allocation (GTK_WIDGET (row), &area);
    if (adjustment && area.y >= 0)
    {
        /* At the first actionable row, show any heading above it too. */
        auto above = index - 1;
        while (above >= 0 && !palette.rows[above].run)
            --above;
        gtk_adjustment_clamp_page (adjustment, above < 0 ? 0 : area.y,
                                   area.y + area.height);
    }
}

/* Move the selection by about one screenful; direction is 1 or -1. */
void select_page (Palette& palette, int index, int direction)
{
    auto row = gtk_list_box_get_row_at_index (palette.list, index);
    auto adjustment = gtk_list_box_get_adjustment (palette.list);
    if (!row || !adjustment)
        return;
    GtkAllocation area;
    gtk_widget_get_allocation (GTK_WIDGET (row), &area);
    if (area.height <= 0)
        return;
    const auto visible = static_cast<int> (gtk_adjustment_get_page_size (adjustment));
    /* Keep one row of the previous page in view. */
    const auto page = std::max (1, visible / area.height - 1);
    const auto last = static_cast<int> (palette.rows.size ()) - 1;
    const auto target = std::clamp (index + direction * page, 0, last);
    /* The first row may be a heading: then turn back to the nearest
     * actionable row. */
    auto beyond = target;
    while (beyond >= 0 && beyond <= last && !palette.rows[beyond].run)
        beyond += direction;
    const bool none = beyond < 0 || beyond > last;
    select_row (palette, target, none ? -direction : direction);
}

void show_row (Palette& palette, const char* label, const std::string& name,
               const std::string& detail, Action run = {}, std::string summary = {},
               std::string complete = "")
{
    add_row (palette, label, name, detail);
    auto row = gtk_list_box_get_row_at_index (palette.list, palette.rows.size ());
    if (!run)
    {
        gtk_list_box_row_set_selectable (row, FALSE);
        gtk_list_box_row_set_activatable (row, FALSE);
    }
    palette.rows.push_back ({std::move (run), std::move (complete), std::move (summary)});
}

void set_line (Palette& palette, const std::string& text)
{
    gtk_entry_set_text (palette.entry, text.c_str ());
    gtk_entry_grab_focus_without_selecting (palette.entry);
    gtk_editable_set_position (GTK_EDITABLE (palette.entry), -1);
}

void update_results (Palette& palette);

/* The targets of a link which has several. */
void show_targets (Palette& palette, const std::string& typed)
{
    const auto& link = palette.context.links[palette.choosing];
    std::vector<Candidate> found;
    for (const auto& t : link.targets)
        found.push_back ({Kind::account, t.name, t.detail});
    const gnc::palette::Query query{Kind::account, typed};
    for (auto i : gnc::palette::search (found, query, max_results))
    {
        const auto target = link.targets[i];
        show_row (palette, link.word.c_str (), target.name, target.detail,
                  closing (palette, [target](GtkWindow* w)
        {
            follow (w, target);
        }), describe (target));
    }
}

/* No verb yet: links from the current object, then the commands. */
void show_help (Palette& palette, const std::string& line)
{
    std::vector<std::string> words;
    for (const auto& link : palette.context.links)
        words.push_back (link.word);
    const auto help = gnc::palette::help (line, words);

    if (help.links.empty () && help.verbs.empty ())
        show_row (palette, _("No match"), "", "");
    if (!help.links.empty ())
        show_row (palette, _("Here"), palette.context.title, "");
    for (auto i : help.links)
    {
        const auto& link = palette.context.links[i];
        const auto several = link.targets.size () > 1;
        const auto first = link.targets.front ();
        Action run;
        if (several)
            run = [&palette, i]
            {
                palette.choosing = static_cast<int> (i);
                set_line (palette, "");
                update_results (palette);
            };
        else
            run = closing (palette, [first](GtkWindow* w)
            {
                follow (w, first);
            });
        auto count = g_strdup_printf (_("%zu to choose from"), link.targets.size ());
        auto summary = describe (first);
        if (several)
            summary = format (_("Choose which %s"), link.word);
        show_row (palette, link.word.c_str (), several ? std::string{count} : first.name,
                  several ? "" : first.detail, std::move (run), std::move (summary));
        g_free (count);
    }
    if (!help.links.empty () && !help.verbs.empty ())
        show_row (palette, _("Commands"), "", "");
    for (auto i : help.verbs)
    {
        const auto& verb = gnc::palette::verbs ()[i];
        const auto word = std::string{verb.word} + " ";
        show_row (palette, verb.word, verb_help (verb.kind), "",
                  [&palette, word] { set_line (palette, word); },
                  verb.kind == Kind::find
                      ? std::string{_("Type words to search for")}
                      : format (_("%s: choose by name"), verb_help (verb.kind)), word);
    }
}

void show_matches (Palette& palette, const gnc::palette::Query& query,
                   const std::string& verb)
{
    for (auto i : gnc::palette::search (palette.candidates, query, max_results))
    {
        const auto& c = palette.candidates[i];
        const auto kind = c.kind;
        const auto guid = palette.guids[i];
        const auto report = palette.reports[i];
        show_row (palette, kind_label (kind), c.name, c.detail,
                  closing (palette, [kind, guid, report](GtkWindow* w)
        {
            if (report.empty ())
                open_candidate (w, kind, guid);
            else
                run_report (w, report);
        }), describe (kind, c.name), verb + " " + c.name);
    }
    if (palette.rows.empty ())
        show_row (palette, kind_label (*query.kind), _("No match"), "");
}

void update_results (Palette& palette)
{
    auto children = gtk_container_get_children (GTK_CONTAINER (palette.list));
    g_list_free_full (children, reinterpret_cast<GDestroyNotify> (gtk_widget_destroy));
    palette.rows.clear ();

    const auto line = std::string{gtk_entry_get_text (palette.entry)};
    const auto query = gnc::palette::parse (line);
    if (palette.choosing >= 0)
        show_targets (palette, line);
    else if (!query.kind)
        show_help (palette, line);
    else if (*query.kind == Kind::find)
    {
        const auto text = query.text;
        if (text.empty ())
            show_row (palette, kind_label (Kind::find),
                      _("Type words from a transaction description"), "");
        else
            show_row (palette, kind_label (Kind::find), text,
                      _("in transaction descriptions"),
                      closing (palette, [text](GtkWindow* w)
            {
                find_transactions (w, text);
            }), describe (Kind::find, text));
    }
    else
    {
        const auto start = line.find_first_not_of (' ');
        show_matches (palette, query, line.substr (start, line.find (' ', start) - start));
    }
    gtk_widget_show_all (GTK_WIDGET (palette.list));
    select_row (palette, 0);
    update_summary (palette);
}

void activate (Palette& palette)
{
    auto row = gtk_list_box_get_selected_row (palette.list);
    if (!row)
        return;
    const auto index = static_cast<std::size_t> (gtk_list_box_row_get_index (row));
    if (index >= palette.rows.size () || !palette.rows[index].run)
        return;
    /* The action may rebuild the rows or destroy the palette. */
    auto run = palette.rows[index].run;
    run ();
}

gboolean key_press (GtkWidget*, GdkEventKey* event, gpointer data)
{
    auto& palette = *static_cast<Palette*> (data);
    auto row = gtk_list_box_get_selected_row (palette.list);
    const auto index = row ? gtk_list_box_row_get_index (row) : 0;
    /* The shortcut which opened the palette also closes it. The main
     * window's accelerator does not reach this window. */
    const auto primary = gtk_widget_get_modifier_mask (
        palette.window, GDK_MODIFIER_INTENT_PRIMARY_ACCELERATOR);
    if (gdk_keyval_to_lower (event->keyval) == GDK_KEY_k
        && (event->state & gtk_accelerator_get_default_mod_mask ()) == primary)
    {
        gtk_widget_destroy (palette.window);
        return TRUE;
    }
    switch (event->keyval)
    {
    case GDK_KEY_Escape:
    case GDK_KEY_BackSpace:
        /* From a list of targets, go back to the help. */
        if (palette.choosing >= 0
            && (event->keyval == GDK_KEY_Escape
                || !*gtk_entry_get_text (palette.entry)))
        {
            palette.choosing = -1;
            set_line (palette, "");
            update_results (palette);
            return TRUE;
        }
        if (event->keyval == GDK_KEY_BackSpace)
            return FALSE;
        gtk_widget_destroy (palette.window);
        return TRUE;
    case GDK_KEY_Up:
        select_row (palette, index - 1, -1);
        return TRUE;
    case GDK_KEY_Down:
        select_row (palette, index + 1);
        return TRUE;
    case GDK_KEY_Page_Up:
    case GDK_KEY_KP_Page_Up:
        select_page (palette, index, -1);
        return TRUE;
    case GDK_KEY_Page_Down:
    case GDK_KEY_KP_Page_Down:
        select_page (palette, index, 1);
        return TRUE;
    case GDK_KEY_Return:
    case GDK_KEY_KP_Enter:
        activate (palette);
        return TRUE;
    case GDK_KEY_space:
    case GDK_KEY_KP_Space:
        /* On an empty entry, Space completes like Tab: a leading space
         * would mean nothing anyway. */
        if (*gtk_entry_get_text (palette.entry))
            return FALSE;
        [[fallthrough]];
    case GDK_KEY_Tab:
        if (static_cast<std::size_t> (index) < palette.rows.size ()
            && !palette.rows[index].complete.empty ())
        {
            /* Copy: setting the line rebuilds the rows. */
            const auto text = palette.rows[index].complete;
            set_line (palette, text);
        }
        return TRUE;
    default:
        return FALSE;
    }
}

}

void
gnc_command_palette_show (GtkWindow *parent)
{
    g_return_if_fail (GNC_IS_MAIN_WINDOW (parent));

    auto palette = new Palette{};
    palette->parent = parent;
    palette->window = gtk_window_new (GTK_WINDOW_TOPLEVEL);
    auto window = GTK_WINDOW (palette->window);
    gtk_window_set_title (window, _("Command Palette"));
    gtk_window_set_transient_for (window, parent);
    gtk_window_set_modal (window, TRUE);
    gtk_window_set_destroy_with_parent (window, TRUE);
    gtk_window_set_decorated (window, FALSE);
    gtk_window_set_type_hint (window, GDK_WINDOW_TYPE_HINT_DIALOG);
    gtk_window_set_position (window, GTK_WIN_POS_CENTER_ON_PARENT);
    gtk_window_set_default_size (window, 640, 400);

    auto frame = gtk_frame_new (nullptr);
    auto box = gtk_box_new (GTK_ORIENTATION_VERTICAL, 6);
    gtk_container_set_border_width (GTK_CONTAINER (box), 8);
    auto entry = gtk_search_entry_new ();
    palette->entry = GTK_ENTRY (entry);
    gtk_entry_set_placeholder_text (palette->entry,
                                    _("Choose a command, then type a name"));
    auto scroller = gtk_scrolled_window_new (nullptr, nullptr);
    gtk_scrolled_window_set_policy (GTK_SCROLLED_WINDOW (scroller),
                                    GTK_POLICY_NEVER, GTK_POLICY_AUTOMATIC);
    auto list = gtk_list_box_new ();
    palette->list = GTK_LIST_BOX (list);
    gtk_list_box_set_activate_on_single_click (palette->list, TRUE);
    gtk_container_add (GTK_CONTAINER (scroller), list);
    gtk_list_box_set_adjustment (palette->list,
                                 gtk_scrolled_window_get_vadjustment (GTK_SCROLLED_WINDOW (scroller)));
    gtk_box_pack_start (GTK_BOX (box), entry, FALSE, FALSE, 0);
    gtk_box_pack_start (GTK_BOX (box), scroller, TRUE, TRUE, 0);
    auto summary = gtk_label_new ("");
    palette->summary = GTK_LABEL (summary);
    gtk_label_set_xalign (palette->summary, 0.0);
    gtk_label_set_line_wrap (palette->summary, TRUE);
    gtk_label_set_lines (palette->summary, 2);
    gtk_label_set_ellipsize (palette->summary, PANGO_ELLIPSIZE_MIDDLE);
    gtk_label_set_max_width_chars (palette->summary, 60);
    /* Room for two lines, so the list does not jump. */
    gtk_widget_set_size_request (summary, -1, 40);
    gtk_box_pack_start (GTK_BOX (box), summary, FALSE, FALSE, 2);
    gtk_container_add (GTK_CONTAINER (frame), box);
    gtk_container_add (GTK_CONTAINER (window), frame);

    palette->context = gnc::palette::current_context (GNC_MAIN_WINDOW (parent));
    collect (*palette);
    update_results (*palette);

    g_object_set_data_full (G_OBJECT (window), "palette", palette,
                            [](gpointer p) { delete static_cast<Palette*> (p); });
    g_signal_connect (entry, "changed", G_CALLBACK (+[](GtkEditable*, gpointer p)
    {
        update_results (*static_cast<Palette*> (p));
    }), palette);
    g_signal_connect (window, "key-press-event", G_CALLBACK (key_press), palette);
    g_signal_connect (list, "row-selected",
                      G_CALLBACK (+[](GtkListBox*, GtkListBoxRow*, gpointer p)
    {
        update_summary (*static_cast<Palette*> (p));
    }), palette);
    g_signal_connect (list, "row-activated",
                      G_CALLBACK (+[](GtkListBox*, GtkListBoxRow*, gpointer p)
    {
        activate (*static_cast<Palette*> (p));
    }), palette);
    /* Clicking elsewhere dismisses it. The window is modal, so a click on
     * GnuCash arrives here through the grab and focus does not move. */
    g_signal_connect (window, "button-press-event",
                      G_CALLBACK (+[](GtkWidget* w, GdkEventButton* event, gpointer) -> gboolean
    {
        if (gdk_window_get_toplevel (event->window) == gtk_widget_get_window (w))
            return FALSE;
        gtk_widget_destroy (w);
        return TRUE;
    }), nullptr);
    /* So does switching to another application. */
    g_signal_connect (window, "focus-out-event",
                      G_CALLBACK (+[](GtkWidget* w, GdkEvent*, gpointer) -> gboolean
    {
        gtk_widget_destroy (w);
        return FALSE;
    }), nullptr);

    gtk_widget_show_all (palette->window);
    gtk_widget_grab_focus (entry);
}
