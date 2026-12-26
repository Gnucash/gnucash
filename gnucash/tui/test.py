"""Integration tests. Run with python3 test.py /path/to/gnucash-tui"""
import gzip
from pathlib import Path
import subprocess
import sys
import tempfile

import pexpect
import pyte

exe = str(Path(sys.argv[1]).resolve())
data = (Path(__file__).resolve().parents[2] / "doc/examples/reg_doc_example.gnucash").read_bytes()


def interactive(book, width):
    terminal = pyte.Screen(width, 24)
    stream = pyte.ByteStream(terminal)
    child = pexpect.spawn(exe, [str(book)], dimensions=(24, width), timeout=5)

    def send(keys, expected):
        if keys:
            child.send(keys)
        while True:
            try:
                stream.feed(child.read_nonblocking(65536, timeout=0.25))
            except pexpect.TIMEOUT:
                break
        screen = "\n".join(terminal.display)
        assert expected in screen, (keys, expected, screen)
        return screen

    try:
        send("", "Checking Account")
        send("2", "Car Repair")
        send("J", "Expenses:Auto:Gas")
        send("j\r", "RO  Expenses:Auto:Gas")
        send("\x0f", "RO  Assets:Current Assets:Checking Account")
        send("]", "RO  Expenses:Auto:Gas")
        send("[2/OPENING\r", "Opening Balance")
        assert "Car Repair" not in terminal.display[4]
        send("J", "RO  Equity:Opening Balances")
        send("[", "Filter  OPENING")
        send("\x10gas\r", "RO  Expenses:Auto:Gas")
        send("i", "Split inspector")
        send("q?", "Navigation")
        send("q/absent\r", "No matches")
        child.send("q")
        child.expect(pexpect.EOF)
    finally:
        child.close()
    assert child.exitstatus == 0


with tempfile.TemporaryDirectory() as folder:
    book = Path(folder) / "book with spaces.gnucash"
    for payload in [data, gzip.compress(data)]:
        book.write_bytes(payload)
        before = book.stat().st_mtime_ns
        output = subprocess.check_output([exe, "--snapshot", str(book)], text=True)
        for field in ["2 postings", "-500.00", "4500.00", "450.00", "50.00"]:
            assert field in output, output
        assert book.read_bytes() == payload and book.stat().st_mtime_ns == before
    for width in [80, 118, 160]:
        interactive(book, width)
        assert book.read_bytes() == payload and book.stat().st_mtime_ns == before
        assert list(book.parent.iterdir()) == [book]
        print("Passed", width, "columns")
    book.write_bytes(b"not a GnuCash book")
    assert subprocess.run([exe, "--snapshot", str(book)], capture_output=True).returncode == 1
print("All tests passed")
