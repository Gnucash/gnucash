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


out, _ = run(book, "help command\n? period\nhelp quit\nhelp find\n")
assert "help find" in out and "period last-month" in out and "Try find repair" in out, out
assert "Global Commands" not in out and "Commands for" not in out, out
out, err = run(book, "account Expenses:Auto:Gas\nperiod 2001-05-01 2001-05-31\n"
               "register\nhelp reg\nregister period\n1\nback\nset\n")
assert "register last-month tree" in out and "register 2025-01-01 2025-01-31" in out, out
assert "this query uses 2001-05-01 through 2001-05-31" in out, out
assert "Try help period" in out and "Car Repair>" in err, (out, err)
assert out.count("Closing balance  50.00 USD") == 2, out
out, _ = run(customer, "help invoices\ncustomer JohnDoe\nhelp statement\n")
assert "invoices date last-month" in out and "the latest month with activity" in out, out

out, _ = run(book, "help\n")
assert "----------" not in out and "debug" not in out, out
assert "accounts [<name>]" in out and "Status:" not in out, out
assert not re.search(r"^  (employees|customers|vendors|jobs|invoices|bills|vouchers|credits) ", out, re.M), out
out, err = run(book, "acc\nacc Expenses:Auto\nacc\nacc Gas\nacc\n")
assert "Expenses:Auto:Gas>" in err and "No subaccounts." in out, out
assert "[1] Expenses:Auto:Fees" in out, out
out, _ = run(book, "find repair\n")
assert "Commands for" not in out and "Global Commands" not in out and "\x1b" not in out
assert "Car Repair  500.00 USD" in out, out
out, err = run(book, """account Expenses:Auto
help
2
register 2001-05-28 2001-05-28
set
set colour off
set verbosity superbrief
1
look
back
period all
up
register tree
find repair
""")
assert "Commands for Expenses:Auto" in out and "Open a row" in out
assert "Expenses:Auto:Gas>" in err and "Car Repair>" in err, err[-700:]
assert "The transaction balances." not in out and "500.00 USD" in out, out
assert not re.search(r"^  commands\s", out, re.M) and "Colour: off" in out and "Descriptions: superbrief" in out
assert "Usage: set <setting> <value>" in out and "Commands for Book" not in out
out, _ = run(book, "accouNT Expenses:Auto:Gas\nperiod 2001-05-01 2001-05-31\nreg\n>\n"
             "register\n<\nperiod 2001-02-29\nset\nregister all\n")
assert "Opening balance  500.00 USD" not in out
assert "Opening balance  50.00 USD\nNet change  0.00 USD\nClosing balance  50.00 USD" in out, out
assert "Invalid calendar date" in out and "2001-05-01 through 2001-05-31" in out
assert "[All dates]" in out and out.endswith("Balance  50.00 USD\n")
out, _ = run(customer, "customer JohnDoe\nperiod 2025-02\nhelp\n1\nhelp\n1\nback\ncustomer\n")
assert "Commands for Customer 000001" in out and "Commands for Invoice 000001" in out
invoice_help = out.split("Commands for Invoice 000001", 1)[1]
local, global_menu = invoice_help.split("Global Commands", 1)
assert "entries" not in local and "posting" in local and "accounts [" not in local and "customers [" not in local
assert "accounts [" in global_menu and "customers [" in global_menu and "invoices [" in global_menu
assert out.count("Documents and payments") == 3 and out.count("Outstanding  1.94 AUD") == 2, out
assert "entry-desc" in out and "Commands for Invoice 000001 / entry 1" not in out

# An explicit register range survives a transaction visit without leaking into the prompt.
out, err = run(book, "account Expenses:Auto:Gas\nperiod 2024-01\nregister 2001-05-01 2001-05-31\n"
               "1\nhelp\nlook\nback\n>\n")
assert "2001-05-28  Car Repair>" in err and "] 2001-05-28  Car Repair>" not in err, err
assert "Previous period" not in out and "period <range>" not in out and "Show all splits" not in out
assert out.count("[2]*  Expenses:Auto:Gas") == 2, out
assert "2001-06-01 through 2001-06-30" in out, out

# Register inherits even an empty month or all dates. A new account starts independently.
out, _ = run(book, "account Expenses:Auto:Gas\nperiod 2001-06\nregister\nclear\n"
             "account Expenses:Auto:Gas\nback\nperiod all\nregister\nperiod auto\n")
assert out.count("No matching splits.") == 3, out
assert out.count("[All dates]") == 2, out
assert out.count("2001-05-01 through 2001-05-31") == 3, out
assert "Unknown command" not in out, out
out, _ = run(book, "help\nfind repair\nperiod 2001-05\nhelp\naccounts\nhelp\n")
menus = out.split("Commands for Book")[1:]
assert ["period <range>" in m.split("Global Commands")[0] for m in menus] == [False, True, False], out
assert all("period <range>" not in m.split("Global Commands")[1] for m in menus), out

# Opening and refreshing both show aligned, numbered splits.
notes = '<trn:slots><slot><slot:key>notes</slot:key><slot:value type="string">Garage</slot:value></slot></trn:slots>'
xml = book.replace("Car Repair</trn:description>", "Car Repair</trn:description>" + notes)
xml = xml.replace("f2977</split:id>", "f2977</split:id><split:memo>Parts</split:memo><split:action>Buy</split:action>")
out, _ = run(xml, "set verbosity superbrief\naccount Expenses:Auto:Gas\n1\nlook\n")
assert out.count("Notes: Garage") == out.count("Buy") == out.count("Parts") == out.count("Number: 112") == 2, out
lines = out.splitlines()
heads = [i for i, line in enumerate(lines) if line.split() == ["Account", "Memo", "Action", "R", "Amount", "Value"]]
assert len(heads) == 2, out
for i in heads:
    for line in lines[i+1:i+4]:
        assert line.startswith("[")
        assert line.index("USD") + 3 == lines[i].index("Amount") + 6
        assert len(line) == len(lines[i])

# A scrubbed transaction can sum to zero via an imbalance account.
def checking_name(name):
    return book.replace("<act:name>Checking Account</act:name>", f"<act:name>{name}</act:name>")


out, _ = run(checking_name("Imbalance-USD"),
             "account Expenses:Auto:Gas\n1\nback\nset verbosity superbrief\n1\n")
assert out.count("This transaction has a split in Imbalance-USD.") == 2, out
assert "The transaction balances." not in out and "is unbalanced." not in out, out
assert "-500.00 USD" in out, out
for name in ("Imbalance-USD reserve", "Imbalance-EUR"):
    out, _ = run(checking_name(name), "account Expenses:Auto:Gas\n1\n")
    assert "This transaction has a split in" not in out and "is unbalanced." not in out, out

# Seven multi-split purchases exercise the five-row limit and grouping.
tx = re.findall(r"<gnc:transaction .*?</gnc:transaction>", book, re.S)[-1]
ids = iter(range(100, 200))
copies = []
for day in (24, 27, 26, 28, 23, 22, 25):
    copy = re.sub(r'(?<=:id type="guid">)[a-f0-9]{32}', lambda _: f"{next(ids):032x}", tx)
    copies.append(copy.replace("2001-05-28", f"2001-05-{day}"))
larger = book.replace(tx, "\n".join(copies)).replace('cd:type="transaction">2<', 'cd:type="transaction">8<')
out, err = run(larger, "account expenses:auto\nregister tree\nhome\nfind repair\n")
days = [str(n) for n in range(22, 29)]
assert re.findall(r"2001-05-(\d+)  Car Repair  500.00 USD", out) == days * 2, out
assert re.findall(r"2001-05-(\d+)  Car Repair  Expenses:", out) == [d for d in days for _ in range(2)], out

assert "  Balance " not in out, out

# Reusing the same book view must not reuse dates from a different search.
mixed = larger.replace("2001-05-24", "2001-02-24").replace("Car Repair", "Early", 1)
out, _ = run(mixed, "find early\nperiod auto\nfind repair\nperiod auto\n<\n>>\n<<\nperiod auto\n")
assert re.findall(r"\[Date filter\] (\d+-\d+)-01", out) == [
    "2001-02", "2001-05", "2001-04", "2001-05", "2001-05"], out
assert out.count("No more activity in that direction.") == 1, out

# Both grouped transactions and register rows include earlier activity.
out, _ = run(larger, "account Expenses:Auto:Gas\nperiod 2001-05-24 2001-05-26\nregister\nfind repair\n")
balances = re.findall(r"  Balance (\d+)\.00 USD", out)
assert balances == ["50", "100", "150", "200", "250", "300", "350"] + ["150", "200", "250"] * 2, out
assert "Closing balance  250.00 USD" in out and "  Value " not in out, out

# Two splits in one account must yield one grouped post-transaction balance.
same = tx.replace("48ecd41fdc87b028871e373d5f2696d0", "716c03ee8edf200384eb974fa160f10c")
out, _ = run(book.replace(tx, same), "account Expenses:Auto:Gas\nregister\n")
values = re.findall(r"  Balance (\d+)\.00 USD", out)
assert len(values) == 3 and values[0] == values[2] == "500" and values[1] in ("50", "450"), out

# A grouped transaction marks both matching splits. A register selects
# exactly one, and a global search carries no account selection.
out, _ = run(book.replace(tx, same), "account Expenses:Auto:Gas\n1\nback\nregister all\n1\nnext\n"
             "home\nfind repair\n1\n")
marks = re.findall(r"^\[(\d+)\]\* +Expenses:Auto:Gas", out, re.M)
assert len(marks) == 4 and sorted(marks[:2]) == sorted(marks[2:]) and marks[0] != marks[1], out
assert out.count("Checking Account  n") == 4, out

# Equal numeric amounts in different currencies still need both columns.
foreign = tx.replace("<cmdty:id>USD", "<cmdty:id>EUR")
out, _ = run(book.replace(tx, foreign), "account Expenses:Auto:Gas\nregister\n")
assert "Amount 50.00 USD  Value 50.00 EUR  Balance 50.00 USD" in out, out

out, err = run(larger, "find repair\n1\nprevious\nnext\nnext\nprevious\nback\n7\nnext\nback\n")
assert out.count("No more rows in that direction.") == 2, out
assert re.findall(r"^\[\d+\] 2001-05-(\d+)  Car Repair", out, re.M) == days * 3, out
assert re.findall(r"2001-05-(\d+)  Car Repair>", err) == ["22", "22", "23", "24", "23", "28", "28"], err

# Account rows follow the engine order, including filtered descendants.
out, _ = run(larger, "account Expenses:Auto\nregister 2001-05-24 2001-05-26 tree\n"
             "1\nback\n6\n")
assert re.findall(r"^\[\d+\] 2001-05-(\d+)  Car Repair  Expenses:", out, re.M) == [
    "24", "24", "25", "25", "26", "26"] * 2, out
assert re.findall(r"posted on 2001-05-(\d+)", out) == ["24", "26"], out
assert "Closing balance  2,500.00 USD" in out or "Closing balance  2500.00 USD" in out, out

out, _ = run(larger, "account Expenses:Auto\nregister 2001-05-24 2001-05-26 tree\n"
             "1\nnext\nprevious\nback\n")
marks = re.findall(r"^\[(\d+)\]\* +Expenses:", out, re.M)
assert len(marks) == 3 and marks[0] == marks[2] != marks[1], out
assert out.count("[6] 2001-05-26") == 2, out

# The selected month and tree query survive empty months and a round trip.
out, _ = run(larger, "account Expenses:Auto\nregister tree\n>\n<<\n1\nback\n>>\n"
             "period 2024-02\n>\n<\naccount Expenses:Auto:Gas\n")
assert out.count("2001-05-01 through 2001-05-31") == 5, out
assert out.count("[14] 2001-05-28") == 3 and "Page " not in out, out
assert "No more activity in that direction." in out and "No matching splits." in out
assert out.count("2024-02-01 through 2024-02-29") == 2, out
assert "2024-03-01 through 2024-03-31" in out, out

out, _ = run(customer, "customer JohnDoe\n<\n<<\n>>\npayments\n<<\n")
assert "2025-03-01 through 2025-03-31\nNo documents." in out, out
assert out.count("2025-02-01 through 2025-02-28") == 2, out
assert "Invoice 000001" not in out.rsplit("Payments\n", 1)[-1], out
assert "2025-02-12  Bank/cash payment" in out.rsplit("Payments\n", 1)[-1], out

# Statements use the same date navigation as numbered listings.
out, _ = run(customer, "customer JohnDoe\nstatement 2025-02-01 2025-02-28\n>\n<<\nperiod all\n")
bounded, full = out.split("[All dates]\n")
feb, empty, restored = bounded.split("[Date filter] ")[-3:]
assert feb == restored and "2025-02-12" in feb, out
assert "2025-03-01 through 2025-03-31" in empty and "Invoice 000001" not in empty, out
assert re.search(r"Closing +0\.00 AUD", empty) and re.search(r"Closing +1\.94 AUD", full), out

# A date-only sort cannot distinguish these. Native ordering uses the
# transaction number, including for the monthly overview.
numbers = [3, 8, 4, 6, 2, 7, 5]
tied = [re.sub(r"2001-05-\d+", "2001-05-28", item)
        .replace(">112</trn:num>", f">{n}</trn:num>").replace("Car Repair", f"Repair {n}")
        for n, item in zip(numbers, copies)]
same_day = larger.replace("\n".join(copies), "\n".join(tied))
out, _ = run(same_day, "account expenses:auto:Gas\nregister\n")
expected = sorted(numbers)
assert list(map(int, re.findall(r"Repair (\d+)", out))) == expected * 2, out

# Move the 50 USD split up to Auto and keep 450 USD in a child.
# A Tuesday in the previous week avoids time-zone boundary effects.
today = date.today()
last_tuesday = today - timedelta(days=today.weekday() + 6)
direct = book.replace("2001-05-28", str(last_tuesday)).replace(
    '716c03ee8edf200384eb974fa160f10c</split:account>',
    'ad1e02d787aa1f9adce351e566ec36e9</split:account>')
out, _ = run(direct, """account expenses:auto
register last-week
register last-week tree
find repair
""")
assert re.findall(r"Car Repair  ([0-9.]+) USD", out) == ["500.00", "50.00"], out
assert re.findall(r"Net change  ([0-9.]+) USD", out) == ["50.00", "500.00"], out
assert out.count("Amount 50.00 USD") == 2 and out.count("Amount 450.00 USD") == 1, out

out, err = run(book, "account expenses:auto:gas\nregister\n1\nhelp\n2\nback\n1\n")
assert "[2]*  Expenses:Auto:Gas" in out and "Open account" in out, out
assert "Opposite account" not in out and "Payment account" not in out
assert "Assets:Current Assets:Checking Account>" in err, err[-600:]
# A failed sibling jump must preserve both the split and register destinations.
out, _ = run(book, "account Expenses:Auto:Gas\nregister all\n1\nprevious\n2\nback\nback\n1\n")
assert "No more rows in that direction." in out, out
assert out.count("[2]*  Expenses:Auto:Gas") == 3, out
assert out.count("Amount 50.00 USD  Balance 50.00 USD") == 2, out

out, _ = run(book, "account Expenses:Auto\nwhere\n2\n1\nback\nlook\nup\nset verbosity verbose\n"
             "account Gas\nup\nset verbosity superbrief\naccount Gas\nlook\n")
assert out.count("Net expenses recorded here") == 4, out
assert out.count("There are no postings directly") == 2, out
assert "Descriptions: superbrief\nExpenses:Auto:Gas\nTransactions" in out
# The register inherits both dates and stride. Settings survive back and
# neither a rejected abbreviation nor an invalid date changes the session.
out, _ = run(book, "account Expenses:Auto:Gas\nperiod 2001-04-30 2001-05-27\n>\nreg\n1\n"
             "set screen off\nset colour off\nset verbosity verbose\nback\n"
             "set screen o\nperiod 2001-02-29\ndebug\nset\n")
assert "Ambiguous 'o'" in out and "Invalid calendar date" in out, out
assert "listing    (register #f)  window 2001-05-28 through 2001-06-24 (anchor 2001-04-30 through 2001-05-27)" in out, out
assert "verbosity  verbose  screen off  colour off" in out, out
assert re.findall(r"^  (verbosity|screen|colour) +(\w+)$", out, re.M) == [
    ("verbosity", "verbose"), ("screen", "off"), ("colour", "off")], out

# Diagnostics must not change selection, listing, history or the book.
out, _ = run(book, "debug\naccount Expenses:Auto:Gas\nregister all\n1\ndebug\n"
             "debug history\ndebug rows\ndebug commands\n"
             "debug eval\ndebug\nback\n1\n")
assert "kind       book" in out and "history    2  source account  selection 1  rows 3" in out, out
assert "History  2 (newest first)" in out and "listing    (register #f)" in out, out
assert "local  back  -> (back)" in out, out
assert "swig-pointer" not in out and "Usage: debug" in out, out
assert len(re.findall(r"^\[\d+\] split  2001-05-28  ", out, re.M)) == 3, out
states = re.findall(r"Focus\n  kind +transaction.*?colour auto", out, re.S)
assert len(states) == 2 and states[0] == states[1], out
assert out.count("[2]*") == 2, out

print("Shell checks passed.")
