# SPDX-License-Identifier: GPL-2.0-or-later
"""Boundary and input checks for the native read-only shell."""
from datetime import datetime
from zoneinfo import ZoneInfo
import os
from pathlib import Path
import subprocess
import sys
import tempfile

cli = Path(sys.argv[1]).resolve()
fixture = Path(__file__).resolve().parents[3] / 'doc/examples/reg_doc_example.gnucash'
with tempfile.TemporaryDirectory() as tmp:
    book = Path(tmp) / 'test.gnucash'
    book.write_bytes(fixture.read_bytes())
    commands = """acc Expenses:Auto:Gas
register 2001-05-28 2001-05-28
register 2001-05-29 2001-05-29
register 2001-05-01 2001-06-30
>
<
period 2024-02-29
period 2025-02-29
period 2025-03-01 2025-02-28
period 2006-01
<<
register all
9999999999999999999999999999
1
back
quit
"""
    result = subprocess.run([cli, '--shell', book], input=commands, text=True,
                            env=dict(os.environ, TZ='Australia/Perth', LC_ALL='C'),
                            cwd=tmp, capture_output=True, check=True, timeout=30)
    out = result.stdout
    assert 'Net change  50.00 USD' in out and 'Net change  0.00 USD' in out, out
    assert out.count('2001-05-01 through 2001-06-30') == 2, out
    assert '2001-07-01 through 2001-08-31' in out, out
    assert f'2024-02-29 through {datetime.now(ZoneInfo("Australia/Perth")).date()}' in out, out
    assert 'Invalid calendar date: 2025-2-29' in out, out
    assert 'The start date is after the end date.' in out, out
    assert '2001-05-01 through 2001-05-31' in out.split('2006-01-31')[-1], out
    assert 'Choose a listed number.' in out and '[2]*  Expenses:Auto:Gas' in out, out
    assert book.read_bytes() == fixture.read_bytes() and list(Path(tmp).iterdir()) == [book]
print('Native date and input checks passed.')
