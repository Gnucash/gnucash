# SPDX-License-Identifier: GPL-2.0-or-later
"""Capture Scheme defaults and rendered values or compare a native CLI to the capture."""
import argparse
from datetime import datetime
from fractions import Fraction
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
BOOK = HERE.parents[2] / 'doc/examples/reg_doc_example.gnucash'
GUID = 'a' * 32
TITLE = 'May; "A&B" (bank)'
CASES = {
    'default': {},
    'unreconciled': {'Reconciled Status': 'unreconciled', 'Void Transactions': 'both',
                     'Closing transactions': 'include-both'},
    'cleared': {'Reconciled Status': 'cleared'},
    'void': {'Void Transactions': 'void-only'},
    'closing': {'Closing transactions': 'closing-only'},
    'no-subtotal': {'Primary Subtotal': '#f'},
    'nested': {'Secondary Key': 'description', 'Secondary Subtotal': '#t'},
    'nested-date': {'Secondary Key': 'date', 'Secondary Subtotal for Date Key': 'daily'},
    'no-grand': {'Grand Total': '#f'},
    'register-desc': {'Secondary Sort Order': 'descend'},
    'amount': {'Primary Key': 'amount'},
    'description': {'Secondary Key': 'description'},
    'date-desc': {'Primary Key': 'date', 'Primary Sort Order': 'descend',
                  'Primary Subtotal for Date Key': 'none'},
    'monthly-amount': {'Primary Key': 'date', 'Secondary Key': 'amount'},
    'notes-tie': {'Primary Key': 'notes', 'Secondary Key': 'description'},
    'status-tie': {'Primary Key': 'reconciled-status', 'Secondary Key': 'amount',
                   'Secondary Sort Order': 'descend'},
}
for key in ('account-code', 'reconciled-date', 'corresponding-acc-name', 'corresponding-acc-code',
            'number', 't-number', 'memo', 'none'):
    CASES[key] = {'Secondary Key': key}
for interval in ('daily', 'weekly', 'quarterly', 'yearly'):
    CASES[interval] = {'Secondary Key': 'date', 'Secondary Sort Order': 'descend',
                       'Secondary Subtotal for Date Key': interval}
DUMP = """(gnc:options-for-each
  (lambda (o)
    (format (current-error-port) "OPTION ~a\t~a\t~s~%"
            (gnc:option-section o) (gnc:option-name o) (gnc:option-default-value o)))
  options)
"""


INVENTORY = """
(call-with-output-file (getenv "GNC_TEST_INVENTORY")
 (lambda (port)
  (define (literal value)
    (cond ((list? value) (map literal value))
          ((string-prefix? "#<swig-pointer Account " (format #f "~s" value))
           (gncAccountGetGUID value))
          ((string-prefix? "#<swig-pointer gnc_commodity " (format #f "~s" value))
           (gnc-commodity-get-unique-name value))
          (else value)))
  (gnc:report-templates-for-each
   (lambda (guid template)
     (unless (member guid (gnc:custom-report-template-guids))
       (format port "REPORT ~a\t~a~%" guid (gnc:report-template-name template))
       (gnc:options-for-each
        (lambda (o)
          (format port "FIELD ~a\t~a\t~a\t~s\t~s~%"
                  guid (gnc:option-section o) (gnc:option-name o)
                  (gnc:option-type o) (literal (gnc:option-value o))))
        (gnc:report-template-new-options template)))))))
"""


def inventory_output(data):
    reports = {}
    for line in data.splitlines():
        if line.startswith('REPORT '):
            guid, name = line[7:].split('\t')
            reports[guid] = {'name': name, 'options': {}}
        elif line.startswith('FIELD '):
            guid, section, name, kind, value = line[6:].split('\t', 4)
            value = re.sub(r'#[<]([^>]+) [0-9a-fA-F]+>', r'<\1>', value)
            fields = reports[guid]['options'].setdefault(section, {})
            if name in fields:
                raise ValueError(f'Duplicate {guid}/{section}/{name}')
            fields[name] = {'type': kind, 'initial': value}
    if not reports or any(not r['options'] for r in reports.values()):
        raise ValueError('Incomplete inventory')
    print(json.dumps(reports, indent=2, ensure_ascii=False, sort_keys=True))


def fixture(settings, extra):
    # Only the first, fixed test template is executed by the reference CLI.
    template = (HERE / 'test-saved-reports-2.8').read_text(encoding='utf8').split('\n)\n', 1)[0] + '\n)\n'
    for name, value in settings.items():
        section = 'Sorting' if name.startswith(('Primary', 'Secondary')) else 'Filter'
        if name == 'Grand Total':
            section = 'Display'
        literal = value if value.startswith('#') else "'" + value
        extra += f"""(let ((option (gnc:lookup-option options "{section}" "{name}")))
  ((lambda (o) (if o (gnc:option-set-value o {literal}))) option))
"""
    return template.replace('; Section: General', extra + '; Section: General', 1)


class Rows(HTMLParser):
    def __init__(self):
        super().__init__()
        self.rows = []
        self.cell = None

    def handle_starttag(self, tag, attrs):
        if tag == 'tr':
            self.row = []
        elif tag == 'td':
            self.cell = ''

    def handle_data(self, data):
        if self.cell is not None:
            self.cell += data

    def handle_endtag(self, tag):
        if tag == 'td':
            self.row.append(self.cell.strip())
            self.cell = None
        elif tag == 'tr' and self.row:
            self.rows.append(self.row)


def scheme_rows(html):
    # Fixed USD fixture with default debit/credit columns and US dates.
    if 'No matching transactions found' in html:
        return []
    table = Rows()
    table.feed(html)
    result = []
    for row in table.rows:
        if len(row) >= 7 and re.fullmatch(r'\d+/\d+/\d+', row[-7]):
            row = [''] + row[-7:]
            date = datetime.strptime(row[1], '%m/%d/%y').date().isoformat()
            result.append([date, row[3], row[5]])
        elif any(cell.startswith('Total For') for cell in row):
            result.append(['Subtotal'])
        elif row[0] == 'Grand Total':
            result.append(['Net change'])
        else:
            continue
        debit, credit = [Fraction(s.replace('$', '').replace(',', '') or '0') for s in row[-2:]]
        result[-1].append(str(debit - credit))
    if not result:
        raise ValueError('Missing Scheme detail or total. Check report layout and locale.')
    return result


def native_rows(data):
    result = []
    for row in json.loads(data)['rows']:
        value = row[7]
        amount = str(Fraction(int(value['num']), int(value['denom'])))
        if isinstance(row[2], str) and row[2].startswith('Total For'):
            result.append(['Subtotal', amount])
        elif row[2] == 'Net change':
            result.append([row[2], amount])
        else:
            other = row[3]
            if isinstance(other, dict):
                other = other['text'].split('.')[-1].split(':')[-1]
            result.append([row[1], row[2]['text'], other, amount])
    return result


def compare(args, root):
    env = dict(os.environ, TZ='UTC', LC_ALL='C.UTF-8', LANGUAGE='C', GSETTINGS_BACKEND='memory')
    data = root / 'gnc_data_home'
    data.mkdir()
    env.update(GNC_DATA_HOME=str(data), GNC_CONFIG_HOME=str(root / 'gnc_config_home'))
    if (args.capture or args.inventory) and 'GNC_UNINSTALLED' in env:
        build = Path(env['GNC_BUILDDIR']).resolve()
        for name in ('bin', 'etc', 'lib', 'share'):
            (root / name).symlink_to(build / name, target_is_directory=True)
        env['GNC_BUILDDIR'] = str(root)

    def run(*command):
        result = subprocess.run(command, env=env, capture_output=True, encoding='utf8')
        if result.returncode or not result.stdout:
            raise RuntimeError(f'{command}: {result.stderr}')
        return result

    saved = data / 'saved-reports-2.8'
    if args.inventory:
        saved.write_text(fixture({}, INVENTORY), encoding='utf8')
        inventory = root / 'inventory'
        env['GNC_TEST_INVENTORY'] = str(inventory)
        run(args.inventory, '--report', 'run', '--name', TITLE, BOOK)
        inventory_output(inventory.read_text(encoding='utf8'))
        return
    config = root / 'converted.json'
    reference = HERE / 'trep-reference.json'
    expected = {} if args.capture else json.loads(reference.read_text(encoding='utf8'))
    for key, settings in CASES.items():
        saved.write_text(fixture(settings, DUMP if args.capture else ''), encoding='utf8')
        if args.capture:
            result = run(args.capture, '--report', 'run', '--name', TITLE, BOOK)
            inventory = {}
            for line in result.stderr.splitlines():
                if line.startswith('OPTION '):
                    section, name, value = line[7:].split('\t', 2)
                    if value.startswith('#<swig-pointer gnc_commodity '):
                        value = '<book currency>'
                    inventory.setdefault(section, {})[name] = value
            if not inventory or inventory != expected.setdefault('defaults', inventory):
                raise ValueError('Missing or inconsistent Scheme defaults')
            try:
                expected[key] = scheme_rows(result.stdout)
            except ValueError as error:
                raise ValueError(f'{key}: {error}') from error
        else:
            config.write_text(run(args.check, '--report', 'migrate', '--name', GUID, saved).stdout,
                              encoding='utf8')
            migrated = json.loads(config.read_text(encoding='utf8'))
            filters = migrated['transaction_filters']
            grand = settings.get('Grand Total', expected['defaults']['Display']['Grand Total'])
            if migrated['grand_total'] != (grand == '#t'):
                raise ValueError(f'{key}: wrong grand total setting')
            for level in ('Primary', 'Secondary'):
                subtotal = f'{level} Subtotal'
                enabled = settings.get(subtotal, expected['defaults']['Sorting'][subtotal])
                if migrated[level.lower()]['subtotal'] != (enabled == '#t'):
                    raise ValueError(f'{key}: wrong {subtotal} setting')
                for field, suffix in [('key', 'Key'), ('order', 'Sort Order'),
                                      ('interval', 'Subtotal for Date Key')]:
                    name = f'{level} {suffix}'
                    value = settings.get(name, expected['defaults']['Sorting'][name])
                    if migrated[level.lower()][field] != value:
                        raise ValueError(f'{key}: wrong {name} in migrated settings')
            defaults = expected['defaults']['Filter']
            for field, name in [('reconcile', 'Reconciled Status'), ('voids', 'Void Transactions'),
                                ('closing', 'Closing transactions')]:
                if filters[field] != settings.get(name, defaults[name]):
                    raise ValueError(f'{key}: wrong {name} in migrated settings')
            result = run(args.check, '--report', 'native', '--report-config', config,
                         '--export-type', 'json', BOOK)
            actual = native_rows(result.stdout)
            if actual != expected[key]:
                raise ValueError(f'{key}: {actual!r} differs from Scheme {expected[key]!r}')
    if args.capture:
        if not expected['default']:
            raise ValueError('Empty baseline')
        print(json.dumps(expected, indent=2, ensure_ascii=False))
    else:
        print(f'{len(CASES)} Transaction Report comparisons passed')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument('--inventory', metavar='SCHEME_CLI')
    mode.add_argument('--capture', metavar='SCHEME_CLI')
    mode.add_argument('--check', metavar='NATIVE_CLI')
    with tempfile.TemporaryDirectory() as tmp:
        compare(parser.parse_args(), Path(tmp))
