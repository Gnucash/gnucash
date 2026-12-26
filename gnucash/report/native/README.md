# Native reports

The standalone runner uses the engine and its read-only session API. It does
not initialise Guile, GTK or WebKit. The normal GnuCash build still needs
Guile. The native registry is separate so existing Scheme reports, saved
configurations and embedded report references keep their meaning.

## Build the CLI from source without Guile

The top-level build defaults to the full application. For a headless build
with the XML backend, use a separate build directory.

```sh
cmake -S . -B build-cli -DWITH_GUILE=OFF
cmake --build build-cli --target check --parallel
export GNC_UNINSTALLED=1 GNC_BUILDDIR="$PWD/build-cli"
export GSETTINGS_SCHEMA_DIR="$GNC_BUILDDIR/share/glib-2.0/schemas"
python3 gnucash/report/native/check-exports.py build-cli/bin/gnucash-cli
build-cli/bin/gnucash-cli --report list
build-cli/bin/gnucash-cli --report show --name pnl --start 2001-05-01 --end 2001-05-31 > settings.json
build-cli/bin/gnucash-cli --report run --report-config settings.json --export-type text doc/examples/reg_doc_example.gnucash
```

Add `-DWITH_SQL=ON` to include libdbi backends. With the SQLite driver
installed, the tests compare a SQLite copy against the XML original.
This build omits GTK, Scheme reports and bindings. The commands `list`,
`show` and `run` use the native registry. In a full build they retain
their Scheme behaviour. Both builds support `--report native`.

## Run against an installed engine

From the root of a source checkout with CMake 3.19+, a C++17 compiler,
pkg-config, GLib and GObject development files, Boost.JSON headers, GnuCash
development headers, engine libraries and matching backend modules, run

```sh
cmake -S gnucash/report/native -B build-native -DCMAKE_BUILD_TYPE=Release
cmake --build build-native --parallel
ctest --test-dir build-native --output-on-failure
python3 gnucash/report/native/check-exports.py build-native/gnc-native-report
build-native/gnc-native-report --list
book=doc/examples/reg_doc_example.gnucash
build-native/gnc-native-report pnl "$book" --start 2001-05-27 --end 2001-05-27 --end 2001-05-28 --omit-zero
build-native/gnc-native-report transactions "$book" --start 2001-05-01 --end 2001-05-31 --format csv
build-native/gnc-native-report net-worth "$book" --end 2001-05-27 --end 2001-05-28 --format html --output worth.html
build-native/gnc-native-report journal "$book" --end 2001-12-31 --print-config >journal.json
build-native/gnc-native-report --config journal.json "$book" --format json
```

Set CMAKE_PREFIX_PATH for a nonstandard engine installation. The linked
engine must find its own data and loadable backends. In a GnuCash build
tree use GNC_UNINSTALLED=YES and GNC_BUILDDIR pointing at that tree.
Use a new output filename. Existing files are refused, including the book.

## Share report settings between GTK and the CLI

In a full build, select a report under **Reports → Native Reports**.
The menu passes the template GUID to the options editor. Applying the
settings opens a tab. Refresh reads the current book again. Print uses
the displayed HTML. Tabs store their JSON settings in the window state.

Use **File → Save Report Configuration As…** on the tab to create a new
JSON file. Open it through **Reports → Native Reports → Open Report
Configuration…** or supply it to the CLI. The file contains settings only.
The report always runs against the book you open.

```sh
gnucash-cli --report native --name pnl --start 2001-05-01 --end 2001-05-31 --currency USD --stylesheet ledger --print-config --output-file pnl.json
gnucash-cli --report native --report-config pnl.json --export-type html doc/examples/reg_doc_example.gnucash
```

The Plain style keeps the original table layout. Compact reduces padding
for printing. Ledger adds alternate row shading and marks negative values
in red. The style has no effect on CSV, JSON or text data. The native
loader accepts only the three built-in style names.

## Convert a saved Scheme report

Use `--report migrate` on a copy of `saved-reports-2.8` or on the original.
The reader never runs Scheme. Without a saved GUID it prints a JSON array
of saved names, GUIDs, parent templates and the first problem with each
entry. An empty `problem` means that the settings can be converted.

```sh
gnucash-cli --report migrate saved-reports-2.8
gnucash-cli --report migrate --name "$saved_guid" --output-file converted.json saved-reports-2.8
gnucash-cli --report native --report-config converted.json --export-type html --output-file review.html "$book"
```

Use the inventory's `guid` for `--name`. The `parent` identifies the built-in
template. Omitting `--output-file` writes the selected JSON to stdout.
The converter refuses to overwrite files. Compare the result with the
original report before switching. The native generators have different
layouts, account grouping, currency handling and split allocation.

The converter reads the generated template structure in `report-core.scm`
and the literal option assignments in `bindings/guile/options.scm`. It
supports the following subset.

* Multicolumn Income Statement and Balance Sheet with period duration
  disabled. It reads report titles, dates, zero-balance account visibility,
  common currency and before, nearest or latest prices. The single balance
  sheet snapshot uses only the end date.
* Transaction Report with an explicit account list. Each account GUID must
  exist in the book at render time. Selecting a parent does not implicitly
  select its descendants. Migrated reports preserve one row per selected
  split and support Reconciled Status, Void Transactions and Closing
  transactions. The defaults include all reconciliation states and exclude
  voids and closing entries. Included voids use their former amounts.
  Sorting supports the primary and secondary keys, directions, subtotal
  switches and date intervals. The Grand Total switch controls the final
  net change rows. Subtotals and grand totals are separate per commodity.
  Native subtotal labels use full account names, codes or ISO-style dates.
  The native CLI also accepts repeated
  `--account-guid` for transactions, register and ledger.
* Absolute timestamps use the local calendar. Run the conversion in the
  original time zone. Today and current or previous calendar month, quarter
  and year boundaries stay relative and resolve again on refresh.

Only changed options are written by the Scheme serializer. Supply missing
accounting period boundaries with `--start` and `--end` in YYYY-MM-DD form.
Use `--currency` for an omitted book currency when Common Currency was
enabled. These arguments fill missing settings. Explicit saved settings
take precedence. No book is opened during conversion.

Other templates, embedded reports, queries, unsupported options and
unrecognised expressions cannot be converted. An invalid outer structure,
duplicate GUID or truncated file stops the entire operation. Input must be
UTF-8 and at most 16 MiB. Existing Scheme files remain usable by the full
application.

## Reading the results

* Date boundaries are inclusive and use the engine's local calendar. The
  default end is today. The default start is January 1 of the first end year.
  Repeated ends generate consecutive periods for flows and snapshots for
  balances. Detail reports span the full range. Aging takes one end date.
* Summary uses signed book balances. The balance sheet reverses liabilities
  and equity for display, and includes unclosed earnings. P&L uses differences
  of non-closing balances. Trial balance shows debit and credit by commodity.
  Each row uses an account's own splits, without child roll-up.
* Assets, liabilities and net worth are in **original units**. No market
  valuation or FX conversion is applied by default. A portfolio of shares and currencies
  will have separate series. The trial balance need not balance within a
  commodity after an exchange. The journal includes transaction values.
* Use `--currency AUD` on statements and charts to value each period in AUD.
  The default `--price-source before` asks the engine for a price at or before
  the period end. Choose `nearest` to allow a subsequent quote or `latest` to
  use the most recent price for all periods. A missing or nonpositive rate
  for a nonzero amount fails the report. Exact rational amounts are retained
  through aggregation. A converted trial balance can reflect revaluation.
* For converted balance sheets without trading accounts, unrealised gains
  are holdings less transaction values, translated at each column date.
  Books using trading accounts include those balances under equity instead.
  Unclosed earnings and unrealised gains are separate from Total Equity.
* The original native transaction report decomposes a sole debit or credit when opposite
  split values explain it exactly in the account currency. Other ambiguous
  allocations remain labelled Split Transaction. Net change rows are
  subtotals. Migrated reports skip decomposition. Use the journal for one record per original split.
* Aging sums lot movements through the cutoff using the current lot links.
  Unallocated amounts are separate. Historical changes to lots cannot be
  reconstructed. Invoice lines list posted documents in the selected period.
  These are not customer-facing invoice templates.
* HTML includes links for GnuCash and embeds Chart.js where needed. JSON
  encodes both rational components as strings. CSV quotes the original text.
  Import untrusted book descriptions as text in spreadsheet applications.
  Text output is tab-separated. Output to stdout can be partial on failure.

## Scope

This is an experimental subset. The native GUIDs match corresponding reports
where applicable, but option schemas and report layouts differ. The loader accepts
version 1 settings, version 2 with currency and price source, version 3
with a stylesheet and version 4 with a title, relative dates or selected
accounts. Version 5 adds transaction_filters to a Transaction Report with
explicit accounts. Version 6 adds primary and secondary sorting and
grouping settings and the grand total switch. Older settings retain their
previous ordering and totals. Reimport the Scheme original for version 6. The writer uses the oldest compatible version from 2 onwards.
Only the explicit migration command reads saved Scheme templates.
Keep existing saved reports. Cross-format checks test internal consistency.
Accounting fixtures test specific expected values. Neither establishes full
parity with the original reports.

Before retiring the Scheme path, compare native and Scheme results for
multi-currency valuation, trading accounts, account selections and hierarchies,
relative dates, budgets, lots and cost basis, owner allocations, taxes,
embedded reports, stylesheets and custom exports. Extend migration coverage as the native option schemas grow. The application
also uses Guile outside reporting, including startup, menu extensions,
QIF import, expressions and locale-specific tax code.

## Comparing Transaction Reports

From this directory run the following in the respective CLI environments.
The Scheme CLI only runs a fixed test template from this checkout with
temporary user directories. The native check requires Python 3.8 or newer
and runs under CTest when an interpreter is available.

```sh
python3 check-trep.py --inventory /path/to/scheme/gnucash-cli > inventory.json
python3 check-trep.py --capture /path/to/scheme/gnucash-cli > candidate.json
diff -u trep-reference.json candidate.json
python3 check-trep.py --check /path/to/native/gnucash-cli
```

The inventory lists loaded built-in templates by GUID with effective initial
values for the example book. Locale, preferences, time and installed modules
affect the result. A type of `#f` means the Scheme accessor provided no type.
The inventory does not describe widget dependencies or enumerate choices.

Review changes before updating the reference. Its defaults come from the
Transaction Report option generator before applying fixture overrides.
The 28 cases compare saved filters and sorting choices, row order, dates,
descriptions, other account leaf names, signed USD amounts, subtotal
positions and amounts, and grand totals for one checking account.
They exercise all 15 sort keys, including None, and the date intervals.
The comparison ignores subtotal labels, headings, links, styles,
column presentation and no-match messages. It does not cover multiple
account groups or currencies. Engine tests separately exercise positive
matches for voided, closing, cleared and reconciled splits, multiple
accounts, nested totals and mixed currencies.

The engine handles ordinary sort keys through QOF. Notes, reconciliation
status and grouped dates trigger the stable sort used by the Transaction
Report. Standalone builds against older engines without gnc-unicode.h
fall back to GLib collation for custom text comparisons. Locale-sensitive
ordering may differ in those builds.

The initial capture used this branch's Transaction Report and report
utilities with GnuCash 5.10 libraries. A local substitute for the missing
gnc-date-interval-format formatted the heading only. Repeat the capture
with a matching full build before treating it as a release baseline.
