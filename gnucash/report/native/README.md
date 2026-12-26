# Native report preview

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

In a full application build, choose **Reports → Native Report** for
a GncOptionDB editor. Each application of the settings opens a report tab.
Use Refresh to read changes from the book and Print for a hard copy. The
tab saves its configuration as JSON in the window state. The regular CLI provides
`gnucash-cli --report native` to list reports and, for example,

```sh
gnucash-cli --report native --name pnl --start 2001-05-01 --end 2001-05-31 --currency USD --print-config >pnl.json
gnucash-cli --report native --report-config pnl.json --export-type text doc/examples/reg_doc_example.gnucash
```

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
* The transaction report decomposes a sole debit or credit when opposite
  split values explain it exactly in the account currency. Other ambiguous
  allocations remain labelled Split Transaction. Net change rows are
  subtotals. Use the journal for one record per original split.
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
where applicable, but option schemas and report layouts differ. Version 2
JSON adds currency and price source and still reads version 1 settings. It does not execute or migrate Scheme.
Keep existing saved reports. Cross-format checks test internal consistency.
Accounting fixtures test specific expected values. Neither establishes full
parity with the original reports.

Before retiring the Scheme path, compare native and Scheme results for
multi-currency valuation, trading accounts, account selections and hierarchies,
relative dates, budgets, lots and cost basis, owner allocations, taxes,
embedded reports, stylesheets and custom exports. Migrate saved templates
with a reversible conversion and flag unsupported options. The application
also uses Guile outside reporting, including startup, menu extensions,
QIF import, expressions and locale-specific tax code.
