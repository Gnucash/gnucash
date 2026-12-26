# SPDX-License-Identifier: GPL-2.0-or-later
"""Compare the native exports and replay configurations on repository fixtures."""
import csv
import io
import json
import subprocess
import sys
import tempfile
from fractions import Fraction
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
BOOKS = [
    ROOT / "doc/examples/reg_doc_example.gnucash",
    ROOT / "doc/examples/taxreport.gnucash",
    ROOT / "libgnucash/backend/xml/test/test-files/load-save/sample1.gnucash",
]


def run(*args):
    if PROGRAM.stem == "gnucash-cli":
        if args[0] == "--list":
            args = ["--report", "list"]
        else:
            command = "show" if "--print-config" in args else "run"
            if args[0] == "--config":
                selector, rest = ["--report-config", args[1]], args[2:]
            else:
                selector, rest = ["--name", args[0]], args[1:]
            args = ["--report", command, *selector,
                    *("--export-type" if arg == "--format" else arg for arg in rest if arg != "--print-config")]
    return subprocess.check_output([PROGRAM, *args], encoding="utf-8")


def check_exports(name, book, config):
    args = [name, book, "--start", "1970-01-01", "--end", "2026-12-31"]
    data = json.loads(run(*args, "--format", "json"))
    rows = list(csv.reader(io.StringIO(run(*args, "--format", "csv"))))
    assert rows[0] == data["columns"]
    assert len(rows) == len(data["rows"]) + 1
    for typed, flat in zip(data["rows"], rows[1:]):
        assert len(typed) == len(flat) == len(rows[0])
        for cell, text in zip(typed, flat):
            if isinstance(cell, dict) and "num" in cell:
                assert Fraction(int(cell["num"]), int(cell["denom"])) == Fraction(text)
            else:
                assert (cell if isinstance(cell, str) else cell["text"]) == text
    html = run(*args, "--format", "html")
    assert html.endswith("</html>\n") and html.count("<tr>") == len(rows)
    assert run(*args, "--format", "text").count("\n") == len(rows)
    config.write_text(run(*args, "--print-config"), encoding="utf-8")
    assert json.loads(run("--config", config, book, "--format", "json")) == data


if __name__ == "__main__":
    if not __debug__:
        sys.exit("Run without -O so assertions are enabled")
    PROGRAM = Path(sys.argv[1]).resolve()
    names = [line.split("\t")[0] for line in run("--list").splitlines()]
    assert names and len(names) == len(set(names))
    with tempfile.TemporaryDirectory() as tmp:
        for book in BOOKS:
            original = book.read_bytes()
            for name in names:
                check_exports(name, book, Path(tmp) / "options.json")
            assert book.read_bytes() == original
            print(f"{book.name}: {len(names)} reports passed")
