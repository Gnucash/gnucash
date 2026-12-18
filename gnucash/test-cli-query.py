# SPDX-License-Identifier: GPL-2.0-or-later
"""python3 gnucash/test-cli-query.py /path/to/gnucash-cli"""
from pathlib import Path
import re
import subprocess
import sys
import tempfile

root = Path(__file__).resolve().parents[1]


def run(source, *commands):
    with tempfile.TemporaryDirectory() as tmp:
        book = Path(tmp) / "sample.gnucash"
        book.write_bytes(source.read_bytes())
        result = subprocess.run([sys.argv[1], "--query", str(book)], check=True,
                                input="\n".join(commands) + "\n", text=True,
                                capture_output=True, timeout=30)
        assert book.read_bytes() == source.read_bytes()
        assert list(book.parent.iterdir()) == [book]
        return result.stdout


register = root / "doc/examples/reg_doc_example.gnucash"
sample = root / "libgnucash/backend/xml/test/test-files/load-save/sample1.gnucash"
rows = run(register, "a checking account", "s @1", "sh 1", "k 1", "t @2")
assert rows.splitlines()[1].startswith("1\t2001-05-27\tOpening Balance\t")
assert rows.splitlines()[2].startswith("2\t2001-05-28\tCar Repair\t")
assert rows.rstrip().endswith("1\t2001-05-28\tCar Repair")
for command in ("t", "s"):
    dates = [line.split("\t")[1] for line in run(register, command).splitlines()]
    assert dates == sorted(dates)
assert run(register, "transactions car repair") == run(register, 't "CAR REPAIR"')
assert "Fuzzy Dice" in run(sample, "v yoyo", "b @1", "en @1", "sh 1")
assert "2010-12-07" in run(sample, "b yoyo1")

# The checking account holds AUD while the transaction is denominated in USD.
# Only change the temporary fixture. Check both split and transaction views.
with tempfile.TemporaryDirectory() as tmp:
    fx = Path(tmp) / "fx.gnucash"
    xml = register.read_text()
    start = xml.index('<act:id type="guid">086750b574471db8bf9013a7c4516684')
    xml = xml[:start] + xml[start:].replace(">USD<", ">AUD<", 1)
    fx.write_text(xml.replace("<split:quantity>-50000/100", "<split:quantity>-75000/100"))
    output = run(fx, "a checking account", "s @1", "sh 2", "t @2", "sh 1")
    assert "-75000/100" in output
    assert len(re.findall(r"Amount -750[.,]00 AUD\s+Value -500[.,]00 USD", output)) == 2

detail = run(sample, "b yoyo1", "sh 1", "en @1", "sh 1")
assert re.search(r"Outstanding 585[.,]00 USD", detail)
assert re.search(r"Qty 300\s+Expenses:Office Supplies 1[.,]95 USD", detail)
