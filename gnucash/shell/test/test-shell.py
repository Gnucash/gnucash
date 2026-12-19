"""Run from the build environment with gnucash-cli as the first argument."""
# SPDX-License-Identifier: GPL-2.0-or-later
from datetime import date, timedelta
from pathlib import Path
import os
import re
import subprocess
import sys
import tempfile

root = Path(__file__).resolve().parents[3]
cli = Path(sys.argv[1]).resolve()
book = (root / "doc/examples/reg_doc_example.gnucash").read_text()
customer = (root / "libgnucash/backend/xml/test/test-files/xml-contents/xml-datafile.gnucash"
            ).read_text().replace("customer-name", "JohnDoe")


def run(xml, commands):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "sample.gnucash"
        path.write_text(xml)
        proc = subprocess.run([cli, "--shell", path], input=commands, text=True,
                              cwd=tmp, capture_output=True, timeout=30,
                              env=dict(os.environ, LC_ALL="C"))
        assert proc.returncode == 0 and "Backtrace:" not in proc.stderr, proc.stderr[-1500:]
        assert path.read_text() == xml and list(Path(tmp).iterdir()) == [path]
        assert "Unknown command" not in proc.stdout, proc.stdout
        return proc.stdout, proc.stderr


today = date.today()
start = date(today.year - int(today <= date(today.year, 4, 4)), 4, 4)
out, err = run(book, """go into expenses:groceries
list last week transactions
show last quarter
compare with previous quarter
list transactions from last 4th April
show from last 4th of April
list transactions since 31st April
go into Expenses:Auto
list transactions between 28th May 2001 and 28th May 2001 including subaccounts
1
show its splits
back
go into Gas
find repair from 2001-05-28 to 2001-05-28
show from 2001-05-28 to 2001-05-28
quit
""")
assert "Expenses:Groceries>" in err and "Expenses:Auto:Gas>" in err, err[-700:]
assert out.count(f"{start} through {today}") == 2 and "Invalid day" in out, out
assert "2001-05-28  Car Repair  500.00 USD" in out, out
assert "Amount 450.00 USD  Value 450.00 USD" in out, out
assert "2001-05-28  Car Repair  50.00 USD" in out and "Net change  50.00 USD" in out, out
out, err = run(customer, """go into customer JohnDoe
list his invoices and payments from 1st February 2025 to 1st February 2025
list his invoices and payments from 2nd February 2025 to 3rd February 2025
list his invoices and payments from last 4th april
""")
assert "JohnDoe" in err and out.count("Invoice 000001") >= 1, out
assert "2025-02-02 through 2025-02-03\nNo matching documents." in out, out
assert f"{start} through {today}" in out, out

# A single sequence covers children and postings, including after navigation.
out, err = run(book, "go into Expenses:Auto\n2\nup\n5\nshow its splits\n")
assert "Subaccounts\n1. Expenses:Auto:Fees\n2. Expenses:Auto:Gas" in out, out
assert "Expenses:Auto:Gas>" in err and "Amount 450.00 USD" in out, out
assert out.count("Recent transactions including subaccounts\n5. 2001-05-28  Car Repair  500.00 USD") == 2, out
assert "Recent transactions\n1. 2001-05-28  Car Repair  50.00 USD" in out, out
out, err = run(customer, "go into customer JohnDoe\n1\nshow its lines\n")
assert "Recent documents\n1. 2025-02-01  Invoice 000001" in out and "entry-desc" in out, out

# Seven multi-split purchases exercise the five-row limit and grouping.
tx = re.findall(r"<gnc:transaction .*?</gnc:transaction>", book, re.S)[-1]
ids = iter(range(100, 200))
copies = []
for day in (24, 27, 26, 28, 23, 22, 25):
    copy = re.sub(r'(?<=:id type="guid">)[a-f0-9]{32}', lambda _: f"{next(ids):032x}", tx)
    copies.append(copy.replace("2001-05-28", f"2001-05-{day}"))
larger = book.replace(tx, "\n".join(copies)).replace('cd:type="transaction">2<', 'cd:type="transaction">8<')
out, err = run(larger, "go into expenses:auto\n")
assert re.findall(r"2001-05-(\d+)  Car Repair  500.00 USD", out) == ["28", "27", "26", "25", "24"], out

# A date-only sort cannot distinguish these. Native ordering uses the
# transaction number, including for the five-row preview cutoff.
numbers = [3, 8, 4, 6, 2, 7, 5]
tied = [re.sub(r"2001-05-\d+", "2001-05-28", item)
        .replace(">112</trn:num>", f">{n}</trn:num>").replace("Car Repair", f"Repair {n}")
        for n, item in zip(numbers, copies)]
same_day = larger.replace("\n".join(copies), "\n".join(tied))
out, _ = run(same_day, "go into expenses:auto:Gas\nlist t\nlist s\nshow latest\n")
expected = sorted(numbers, reverse=True)
assert list(map(int, re.findall(r"Repair (\d+)", out))) == expected[:5] + expected * 2 + expected[:1] * 4, out

# Move the 50 USD split up to Auto and keep 450 USD in a child.
# A Tuesday in the previous week avoids time-zone boundary effects.
last_tuesday = today - timedelta(days=today.weekday() + 6)
direct = book.replace("2001-05-28", str(last_tuesday)).replace(
    '716c03ee8edf200384eb974fa160f10c</split:account>',
    'ad1e02d787aa1f9adce351e566ec36e9</split:account>')
out, _ = run(direct, """go into expenses:auto
list last week
list last week including subaccounts
find repair last week
show last week including subaccounts
show last week
list last week splits
""")
assert re.findall(r"Car Repair  ([0-9.]+) USD", out) == ["500.00", "50.00", "500.00", "50.00"], out
assert re.findall(r"Net change  ([0-9.]+) USD", out) == ["500.00", "50.00"], out
assert "Amount 50.00 USD" in out and "Amount 450.00 USD" not in out, out

# Help is observational. Asking for it must not invalidate numbers or dates.
out, _ = run(book, "help\ngo into expenses:auto\n?\n5\nhelp\nshow its splits\n?\n"
             "back\nshow last quarter\nhelp\ncompare with previous quarter\n")
_, root_help, account, tx, splits, quarter = out.split("Actions for ")
assert "customer NAME" in root_help and " | back" not in root_help, root_help
assert "1-5  Open a row" in account and "compare with" not in account, account
assert "transaction  2001-05-28" in tx and "show its splits" in tx and "find insurance" not in tx, tx
assert "1-3  Open a row" in splits, splits
assert "compare with previous quarter" in quarter and "through" in quarter, quarter
assert "Open a row" not in quarter, quarter
out, _ = run(customer, "customer JohnDoe\nhelp\n1\n?\n")
_, owner, invoice = out.split("Actions for ")
assert "list their invoices and payments" in owner and "open bills" not in owner, owner
assert "show its lines" in invoice and "when was it paid?" in invoice, invoice
# Brief remembers object identity across lookups. Location preserves selection.
out, _ = run(book, """go into Expenses:Auto
where am I?
2
examine 1
back
look
up
verbose
go into Gas
up
superbrief
go into Gas
examine
""")
assert out.count("Net expenses recorded here") == 4, out
assert "You came here from Expenses:Auto:Gas." in out and "The transaction balances." in out, out
assert "Descriptions: superbrief\nExpenses:Auto:Gas\nRecent transactions" in out, out
assert out.count("There are no postings directly") == 2, out
out, _ = run(customer, "customer JohnDoe\n1\nback\n1\nlook\n")
assert out.count("You are examining Invoice 000001") == 2, out
assert out.count("You are viewing Customer") == 1 and "entry-desc" in out, out
out, err = run(book, """go into expenses:auto:gas
1
go to the other account
where am i
follow the payment
back
2
go to transaction
go to the other account
1
""")
assert out.count("Which account would you like to visit?") == 2, out
assert "You are examining a split in Expenses:Auto:Gas" in out, out
assert "Assets:Current Assets:Checking Account>" in err, err[-600:]
out, _ = run(book, "go into Expenses:Auto\n5\nfollow the payment\n")
assert "no direct split" in out, out
print("Shell checks passed.")
