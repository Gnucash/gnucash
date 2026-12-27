"""Check that methods return Python objects rather than raw SWIG pointers.

A method added with ClassFromFunctions.add_method() returns whatever SWIG
returns. If that is a pointer to a type with its own Python class, the method
should be passed to methods_return_instance() (or, for a list,
methods_return_instance_lists()) so that callers get that class.

The C return types come from the signatures SWIG puts in the docstrings of
gnucash_core_c, so new methods are checked without being added here. Lists
are always reported, including a plain GList, whose signature doesn't say what
it contains.
"""

import inspect
import re
from unittest import TestCase, main

from gnucash import gnucash_business, gnucash_core, gnucash_core_c
from gnucash.function_class import ClassFromFunctions

# C types whose Python class has no constructor function to infer them from.
EXTRA_TYPES = {
    'GNCPriceDB': 'GncPriceDB',
    'GncOwner': 'GnuCashBusinessEntity',
    'gnc_commodity_namespace': 'GncCommodityNamespace',
}

# Classes whose constructor function doesn't return a type of their own. They
# aren't checked: the predicates' prefix scans only repeat Query's methods.
NO_OWN_TYPE = {
    'GUIDString', 'QueryBooleanPredicate', 'QueryDatePredicate',
    'QueryGuidPredicate', 'QueryInt32Predicate', 'QueryNumericPredicate',
    'QueryStringPredicate',
}

# Methods that return raw pointers. When you wrap or remove one, delete it from
# its list; the test fails until you do.

# These should only need passing to methods_return_instance() or
# methods_return_instance_lists().
TODO_FIX_UNWRAPPED = {
    'Account.FindEarliestOpenLot',
    'Account.FindLatestOpenLot',
    'Account.FindOpenLots',
    'Account.GainsAccount',
    'Account.GetAssociatedAccount',
    'Account.GetNoclosingBalanceAsOfDateInCurrency',
    'Account.GetNoclosingBalanceChangeForPeriod',
    'Account.GetNoclosingBalanceChangeInCurrencyForPeriod',
    'Account.GetReconciledBalanceAsOfDate',
    'Account.create_root',
    'Account.get_map_guid_entry',
    'Account.imap_find_account',
    'Account.imap_find_any',
    'Account.lookup_by_opening_balance',
    'Account.lookup_by_type_and_commodity',
    'BillTerm.GetTerms',
    'BillTerm.Lookup',
    'Customer.GetJoblist',
    'Customer.Lookup',
    'Employee.GetCCard',
    'Employee.Lookup',
    'Entry.GetBalDiscountValue',
    'Entry.GetBalTaxValue',
    'Entry.GetBalValue',
    'Entry.GetDocDiscountValue',
    'Entry.GetDocQuantity',
    'Entry.GetDocTaxValue',
    'Entry.GetDocValue',
    'Entry.GetPrice',
    'Entry.Lookup',
    'GncCommodity.find_commodity_by_guid',
    'GncLot.get_cached_invoice',
    'GncPrice.invert',
    'GncPrice.lookup',
    'GncPriceDB.get_db',
    'GnuCashBusinessEntity.FindOffsettingSplit',
    'GnuCashBusinessEntity.GetEndGUID',
    'GnuCashBusinessEntity.RetGUID',
    'Invoice.Copy',
    'Invoice.GetInvoiceFromLot',
    'Invoice.GetInvoiceFromTxn',
    'Invoice.GetPrice',
    'Invoice.Lookup',
    'Job.GetRate',
    'Job.Lookup',
    'Query.copy',
    'Query.invert',
    'Query.merge',
    'Split.AssignToLot',
    'Split.GetAdjustedAmount',
    'Split.GetCapGainsSplit',
    'Split.GetGainsSourceSplit',
    'Split.GetLot',
    'TaxTable.GetDefault',
    'TaxTable.GetTables',
    'TaxTable.Lookup',
    'TaxTable.LookupByName',
    'TaxTable.ReturnChild',
    'TaxTableEntry.GetAccount',
    'TaxTableEntry.GetAmount',
    'Transaction.CloneNoKvp',
    'Transaction.GetAPARAcctSplitList',
    'Transaction.GetFirstAPARAcctSplit',
    'Transaction.GetFirstPaymentAcctSplit',
    'Transaction.GetPaymentAcctSplitList',
    'Transaction.Lookup',
    'Vendor.Lookup',
}

# These need more than that, or shouldn't be in the bindings at all.
NEEDS_TRIAGE_UNWRAPPED = {
    # These lists hold strings or numbers, not objects, so reading them crashes.
    'Account.list_name_violations',
    'GnuCashBusinessEntity.GetAccountTypesList',
    # Lists of C structs that have no Python class.
    'Account.imap_get_info',
    'Account.imap_get_info_bayes',
    'Entry.GetDocTaxValues',
    'Invoice.GetTotalTaxList',
    # The list typemap doesn't handle what these return.
    'Query.get_books',
    'Query.get_term_type',
    'TaxTable.GetEntries',
    # Pointers to a cached gnc_numeric rather than a value.
    'Customer.GetCachedBalance',
    'Vendor.GetCachedBalance',
    # It isn't clear that the arguments can be passed from Python.
    'Account.imap_find_account_bayes',
    'GnuCashBusinessEntity.CreatePaymentLotSecs',
    # The type depends on the query, so wrap each result by its SWIG type.
    'Query.last_run',
    'Query.run',
    'Query.run_subquery',
    # These don't take an object first, so calling them always fails.
    'GUID.malloc',
    'GUID.new',
    'GUID.null',
    'GncNumeric.error',
    'GncNumeric.from_string',
    'GncNumeric.zero',
    'GnuCashBusinessEntity.New',
    'Invoice.GetTypeListForOwnerType',
    'Query.build_param_list',
    'Query.create_for',
    # The prefix scan put these on the wrong class.
    'Bill.TermCreate',
    'Bill.TermGetDiscount',
    'Bill.TermGetParent',
    'Bill.TermGetTerms',
    'Bill.TermLookup',
    'Bill.TermLookupByName',
    'Bill.TermReturnChild',
    'GncCommodity.namespace_get_commodity_list',
    'GncCommodity.table_add_namespace',
    'GncCommodity.table_find_full',
    'GncCommodity.table_find_namespace',
    'GncCommodity.table_get_commodities',
    'GncCommodity.table_get_namespaces',
    'GncCommodity.table_get_namespaces_list',
    'GncCommodity.table_get_quotable_commodities',
    'GncCommodity.table_insert',
    'GncCommodity.table_lookup',
    'GncCommodity.table_lookup_unique',
    'TaxTable.EntryCreate',
    'TaxTable.EntryGetAccount',
    'TaxTable.EntryGetAmount',
    # Unused since Register2 was removed; delete it rather than wrap it.
    'Transaction.CopyToClipBoard',
}

LISTED = TODO_FIX_UNWRAPPED | NEEDS_TRIAGE_UNWRAPPED


def return_type(function_name):
    """Return a C function's return type, without const or *, or ''."""
    doc = getattr(gnucash_core_c, function_name).__doc__ or ''
    match = re.match(r'\w+\(.*\) -> (.+)$', doc.partition('\n')[0])
    return re.sub(r'\bconst\b|[*\s]', '', match[1]) if match else ''


def binding_classes():
    for module in (gnucash_core, gnucash_business):
        for name, cls in inspect.getmembers(module, inspect.isclass):
            if (issubclass(cls, ClassFromFunctions)
                    and cls.__module__ == module.__name__):
                yield name, cls


def python_class_names():
    """Map each C type to the name of the Python class that wraps it."""
    types = dict(EXTRA_TYPES)
    for name, cls in binding_classes():
        constructor = vars(cls).get('_new_instance')
        if constructor and name not in NO_OWN_TYPE:
            types[return_type(constructor)] = name
    return types


def unwrapped_methods():
    types = python_class_names()
    found = set()
    for name, cls in binding_classes():
        if name in NO_OWN_TYPE:
            continue
        for method_name in vars(cls):
            # Wrapping replaces the function, so only raw methods have this.
            function_name = getattr(getattr(cls, method_name),
                                    'c_function_name', None)
            if (not hasattr(gnucash_core_c, function_name or '')
                    or function_name == vars(cls).get('_new_instance')):
                continue
            returned = return_type(function_name)
            if returned in types or returned.endswith('List'):
                found.add(f'{name}.{method_name}')
    return found


class TestReturnWrapping(TestCase):
    def test_signatures_are_readable(self):
        """Fail if SWIG's format changes, rather than checking nothing."""
        self.assertEqual(return_type('gnc_lot_get_account'), 'Account')
        self.assertEqual(return_type('xaccAccountGetSplitList'),
                         'SplitList')
        self.assertEqual(python_class_names()['GNCLot'], 'GncLot')

    def test_no_new_unwrapped_methods(self):
        new = sorted(unwrapped_methods() - LISTED)
        self.assertEqual(new, [], 'These return raw SWIG pointers. Pass them '
                         'to methods_return_instance() or '
                         'methods_return_instance_lists() in gnucash_core.py '
                         'or gnucash_business.py, or add them to a list in '
                         'this file.')

    def test_lists_are_current(self):
        stale = sorted(LISTED - unwrapped_methods())
        self.assertEqual(stale, [], 'These are wrapped or gone; remove them '
                         'from the lists in this file')


if __name__ == '__main__':
    main()
