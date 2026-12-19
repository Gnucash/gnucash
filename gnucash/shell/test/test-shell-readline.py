"""POSIX terminal checks. Pass gnucash-cli and --readline if installed."""
# SPDX-License-Identifier: GPL-2.0-or-later
import fcntl
import os
from pathlib import Path
import pty
import re
import select
import struct
import unicodedata
import subprocess
import sys
import tempfile
import time
import termios

cli = Path(sys.argv[1]).resolve()
book = Path(__file__).resolve().parents[3] / "doc/examples/reg_doc_example.gnucash"
editing = "--readline" in sys.argv[2:]
with tempfile.TemporaryDirectory() as tmp:
    history = Path(tmp) / "history"
    env = dict(os.environ, TERM="xterm", LC_ALL="C", INPUTRC=os.devnull,
               GUILE_HISTORY=str(history), HOME=tmp)
    env.pop("NO_COLOR", None)
    master, slave = pty.openpty()
    # Keep stdout separate to check that readline uses the prompt port.
    with subprocess.Popen([cli, "--shell", book], env=env, cwd=tmp,
                          stdin=slave, stderr=slave, stdout=subprocess.PIPE) as proc:

        def prompt(expected):
            end = time.monotonic() + 20
            buf = b""
            while expected not in buf:
                if not select.select([master], [], [], max(0, end - time.monotonic()))[0]:
                    raise AssertionError(buf[-500:])
                buf += os.read(master, 4096)

        try:
            prompt(b"/> ")
            os.write(master, b"account Expenses:Auto:Gas\r")
            prompt(b"Expenses:Auto:Gas> ")
            if editing:
                os.write(master, b"hel\t\r")
                prompt(b"Expenses:Auto:Gas> ")
                os.write(master, b"\x1b[A\r")
            else:
                os.write(master, b"help\r")
            prompt(b"Expenses:Auto:Gas> ")
            os.write(master, b"\x04")
            out, _ = proc.communicate(timeout=10)
            assert proc.returncode == 0, proc.returncode
            # Keep the slave open while draining terminal output after exit.
            tail = b""
            while select.select([master], [], [], 0)[0]:
                tail += os.read(master, 4096)
            assert tail.count(b"\n") == 1, tail
            assert b"\x1b[" not in out, out
            assert not out.endswith(b"\n\n"), out
            assert out.count(b"Commands for Expenses:Auto") == (2 if editing else 1), out
            assert b"----------" not in out and b"Loading [" not in out, out
            assert b"Gas> " not in out and b"account Expenses:Auto:Gas" not in out, out
            assert not history.exists()
        finally:
            if proc.poll() is None:
                proc.kill()
            os.close(slave)
            os.close(master)

    # Readline itself can emit terminal controls. Check SGR separately.
    def transcript(commands=b"account Expenses:Auto\r?\r99\rq\r", columns=110, height=40, source=book, **settings):
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", height, columns, 0, 0))
        try:
            with subprocess.Popen([cli, "--shell", source], env={**env, **settings}, cwd=tmp,
                                  stdin=slave, stdout=slave, stderr=slave) as proc:
                try:
                    result = bytearray()
                    if isinstance(commands, tuple):
                        before, new_height, after = commands
                        os.write(master, before)
                        while result.count(b"Expenses:Auto:Gas> ") < before.count(b"\r"):
                            assert select.select([master], [], [], 10)[0], result
                            result.extend(os.read(master, 4096))
                        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", new_height, columns, 0, 0))
                        commands = after
                    if commands.startswith(b"\x0c"):
                        os.write(master, b"\x0c")
                        while result.count(b"Expenses:Auto:Gas> ") < 3:
                            assert select.select([master], [], [], 10)[0], result
                            result.extend(os.read(master, 4096))
                        commands = commands[1:]
                    os.write(master, commands)
                    end = time.monotonic() + 20
                    while proc.poll() is None or select.select([master], [], [], 0)[0]:
                        if time.monotonic() > end:
                            raise AssertionError(result[-500:])
                        if select.select([master], [], [], 0.1)[0]:
                            result.extend(os.read(master, 4096))
                    assert proc.returncode == 0, result
                    assert b"Choose a listed number." in result, result
                    assert b"\x01" not in result and b"\x02" not in result, result
                    return result
                finally:
                    if proc.poll() is None:
                        proc.kill()
        finally:
            os.close(slave)
            os.close(master)

    dated = transcript(b"99\raccount Expenses:Auto:Gas\rperiod 2001-05\r"
                       b"register\r>\rregister all\rperiod auto\rquit\r", columns=100)
    assert b"\x1b[33m[Date filter]\x1b[0m" in dated and b"[All dates]" in dated, dated
    assert b"2001-06-01 through 2001-06-30" in dated and b"[default " not in dated, dated
    # Date navigation appears and disappears without a change of object.
    assert dated.count(b"Global Commands") == 6, dated
    # The compact menu still offers both groups. Explicit help stays complete.
    compact = transcript(b"account Expenses:Auto:Gas\rhelp\r99\rq\r", height=8, NO_COLOR="1")
    assert b"Commands for Expenses:Auto:Gas  ?\r\nGlobal Commands  help" in compact, compact
    assert compact.count(b"register [period] [tree]") == 1, compact
    assert compact.count(b"Global Commands") == 3, compact
    colour = transcript()
    assert b"\x1b[1;36maccounts\x1b[0m [<name>]" in colour and b"\x1b[31mChoose a listed number." in colour
    erase = b"\x1b[2J\x1b[H"
    assert b"Loading [                    ]   0%" in colour, colour
    assert b"Loading [####################] 100%" in colour, colour
    assert colour.count(erase) == 1
    # Screen=on clears for a listing. Help, diagnostics and rejected commands
    # leave the listing visible without repeating either menu.
    dispatch = transcript(b"set screen on\raccounts\rwhere\rhelp accounts\rdebug history\r"
                          b"period invalid\r99\rq\r", NO_COLOR="1")
    assert dispatch.count(erase) == 1 and dispatch.count(b"Global Commands") == 2, dispatch
    assert b"History  0" in dispatch and b"Unknown command" in dispatch, dispatch
    ctrl = transcript((b"account Expenses:Auto:Gas\rregister all\r", 40, b"\x0c99\rq\r"), NO_COLOR="1")
    assert ctrl.count(erase) == 2, ctrl
    refreshed = ctrl.rsplit(erase, 1)[1]
    assert b"[All dates]" in refreshed and b"Balance " in refreshed, refreshed
    assert refreshed.count(b"Global Commands") == 1, refreshed
    cleared = transcript(b"account Expenses:Auto:Gas\r99\rclear\rwhere\rq\r", NO_COLOR="1")
    assert cleared.count(erase) == 2, cleared
    screen = cleared.rsplit(erase, 1)[1]
    assert screen.count(b"Commands for Expenses:Auto:Gas") == 1, screen
    assert screen.count(b"Global Commands") == 1, screen
    assert screen.count(b"Expenses:Auto:Gas> ") == 2, screen
    assert erase not in transcript(TERM="dumb")
    for term in ("xterm", "dumb"):
        session = transcript(b"account Expenses:Auto\r2\rhelp\r? reg\rwhere\r99\rbogus\rquit\r",
                             NO_COLOR="1", TERM=term)
        assert b"\x1b[0m" not in session and session.count(erase) == (2 if term == "xterm" else 0), session
        assert session.count(b"register last-month tree") == 1, session
        assert session.count(b"-" * 110 + b"\r\nCommands for ") == 4, session
        assert re.findall(rb"Commands for |Global Commands", session) == [
            b"Commands for ", b"Global Commands"] * 4, session
    repeat = transcript(b"account Expenses:Auto:Gas\r>\r<\rlook\rwhere\r99\rbogus\rq\r",
                        NO_COLOR="1")
    assert repeat.count(b"Commands for Expenses:Auto:Gas") == 4, repeat
    assert repeat.count(b"Global Commands") == 5, repeat
    for screen, month in zip(repeat.split(erase)[2:4], (b"2001-06", b"2001-05")):
        screen = screen.split(b"Expenses:Auto:Gas> ", 1)[0]
        assert screen.startswith(b"Account  Expenses:Auto:Gas\r\nTransactions\r\n[Date filter] " + month), screen
        assert screen.count(b"Commands for Expenses:Auto:Gas") == screen.count(b"Global Commands") == 1, screen
    assert repeat.count(b"Expenses:Auto:Gas> ") == 7, repeat
    commands = b"account Expenses:Auto:Gas\rregister all\r1\r99\rquit\r"
    path = b"Expenses:Auto:Gas > Transaction"
    wide = transcript(commands, NO_COLOR="1")
    assert path in wide, wide
    account = wide.split(path)[0].splitlines()
    balance = next(line for line in account if line.startswith(b"Balance "))
    amount = next(line for line in account if b"Account" in line and b"Balance" in line)
    amount = amount.split(b"> ")[-1]  # Plain input may leave the prompt on the header line.
    assert balance.endswith(b"50.00 USD") and len(balance) == amount.index(b"Balance") + 7, wide
    assert b"Balance " not in wide.split(path)[1], wide
    table = wide.split(path)[1].split(b"Splits\r\n")[1].splitlines()
    header, *rows = table[:4]
    assert header.split() == [b"Account", b"R", b"Amount", b"Value"], table
    assert len(rows) == 3 and all(b"Car Repair" not in row for row in rows), rows
    assert all(row.index(b"USD") + 3 == header.index(b"Amount") + 6 for row in rows), rows
    assert all(len(row) == len(header) for row in rows), rows
    narrow = transcript(commands, columns=46, NO_COLOR="1")
    assert b"-" * 46 + b"\r\nCommands for " in narrow, narrow
    table = narrow.split(path)[1].split(b"Splits\r\n")[1].splitlines()[:4]
    assert all(len(row.decode()) <= 46 for row in table), table
    assert b"-500.00 USD" in table[1] and b"450.00 USD" in table[3], table
    tiny = transcript(commands, columns=30, NO_COLOR="1")
    assert b"Amount  -500.00 USD" in tiny and b"Value  450.00 USD" in tiny, tiny

    # Give a single month enough rows to require several pages.
    xml = book.read_text()
    tx = re.findall(r"<gnc:transaction .*?</gnc:transaction>", xml, re.S)[-1]
    ids = iter(range(100, 500))
    copies = [re.sub(r'(?<=:id type="guid">)[a-f0-9]{32}', lambda _: f"{next(ids):032x}", tx)
              .replace("Car Repair", f"Purchase {n:02d}").replace(">112</trn:num>", f">{n}</trn:num>")
              for n in range(1, 31)]
    many = Path(tmp) / "many.gnucash"
    many.write_text(xml.replace(tx, "\n".join(copies)).replace('cd:type="transaction">2<',
                                                              'cd:type="transaction">31<'))
    paged = transcript(b"account Expenses:Auto:Gas\r]\rdebug\r10\rback\r[\r99\rq\r",
                       height=19, source=many, NO_COLOR="1")
    assert re.findall(rb"Page (\d+)/\d+", paged) == [b"1", b"2", b"2", b"1"], paged
    assert b"page       2/" in paged and b"interactive? #t" in paged, paged
    assert paged.count(b"Global Commands") == 6, paged
    for screen in paged.split(erase)[1:]:
        assert screen.count(b"Global Commands") == screen.count(b"Commands for ") == 1, screen
        if b"Page " in screen:
            assert screen.startswith(b"Account  Expenses:Auto:Gas\r\n"), screen
    assert b"Purchase 10" in paged and b"Purchase 30" not in paged, paged
    assert len(re.findall(rb"Purchase 10 +50.00 USD +500.00 USD", paged)) == 2, paged
    assert b"[1]" in paged and b"[10]" in paged, paged

    register = transcript(b"account Expenses:Auto:Gas\rregister all\r" + b"]\r" * 8 + b"99\rq\r",
                          height=19, source=many, NO_COLOR="1").split(b"[All dates]")[-1]
    numbers = re.findall(rb"\[(\d+)\] +2001-05-28 +Purchase", register)
    assert list(map(int, numbers)) == list(range(1, 31)), register
    assert len(re.findall(rb"^Balance +1,?500\.00 USD", register, re.M)) == 1, register

    resized = transcript((b"account Expenses:Auto:Gas\r", 16, b"]\r99\rq\r"),
                         height=23, source=many, NO_COLOR="1")
    counts = re.findall(rb"Page \d+/(\d+)", resized)
    assert len(counts) == 2 and int(counts[1]) > int(counts[0]), resized

    # Keep the sample bill total unchanged while exercising different widths.
    xml = (book.parents[2] / "libgnucash/backend/xml/test/test-files/load-save/sample1.gnucash").read_text()
    entry = re.search(r"<gnc:GncEntry .*?</gnc:GncEntry>", xml, re.S)[0]
    extra = (entry.replace("b3ee32323fe145828ccde43f36dd4225", "e" * 32)
             .replace("01:10:43", "01:10:44").replace("Fuzzy Dice", "配送 Cafe\u0301")
             .replace("300000000/1000000", "1000000/1000000")
             .replace("1950000/1000000", "195000000/1000000"))
    sample = Path(tmp) / "bill.gnucash"
    sample.write_text(xml.replace(entry, entry.replace("300000000/", "200000000/") + "\n" + extra))
    if editing:
        local = transcript(b"account Expenses:Auto\racc Ga\t\r99\rq\r", NO_COLOR="1")
        assert b"acc Gas" in local and b"Expenses:Auto:Gas> " in local, local
        unicode_book = Path(tmp) / "unicode.gnucash"
        unicode_book.write_text(sample.read_text().replace("Yoyodyne, Inc.", "Café Sud"))
        accented = transcript("vendor Café S\t\r99\rq\r".encode(), source=unicode_book,
                              NO_COLOR="1", LC_ALL="C.UTF-8")
        assert "vendor Café Sud".encode() in accented, accented
        completed = transcript(b"vendor Yoy\t\rbill yoy\t\raccount Expenses:Office S\t\r"
                               b"reg last-m\t\rset verb sup\t\r99\rq\r", source=sample, NO_COLOR="1")
        for part in (b"vendor Yoyodyne, Inc.", b"bill yoyo1", b"Expenses:Office Supplies> reg last-month",
                     b"set verb superbrief", b"Descriptions: superbrief"):
            assert part in completed, completed

    dated_bills = transcript(b"bills status open\r>\r<<\r99\rq\r", source=sample, NO_COLOR="1")
    assert dated_bills.count(b"Book > Bills (open)\r\n[Date filter]") == 2, dated_bills
    register = transcript(b"account Expenses:Office Supplies\rregister all\r1\rback\r99\rq\r",
                          columns=132, source=sample, NO_COLOR="1")
    lines = register.replace(erase, b"").splitlines()
    heads = [i for i, line in enumerate(lines) if b"Account" in line and b"Balance" in line and b"Links" in line]
    assert len(heads) == 2, lines
    for i in heads:
        assert b"Bill yoyo1" in lines[i+1] and lines[i+2].startswith(b"Balance "), lines
        assert len(lines[i+2]) == lines[i].split(b"> ")[-1].index(b"Balance") + 7, lines
    bill = transcript(b"bill yoyo1\r99\r2\rprevious\rq\r", columns=140, source=sample, LC_ALL="C.UTF-8")
    lines = re.sub(rb"\x1b\[[0-9;]*m", b"", bill).decode().splitlines()
    head = next(i for i, line in enumerate(lines) if "Description" in line and "Qty" in line)
    assert "Account" in lines[head], lines
    assert all("Expenses:Office Supplies" in line for line in lines[head+1:head+3]), lines
    def display_width(line):
        return sum(0 if unicodedata.combining(c) else
                   2 if unicodedata.east_asian_width(c) in "WF" else 1 for c in line)
    assert len(set(map(display_width, lines[head:head+3]))) == 1, lines
    assert lines[head+3].split() == ["Total", "585.00", "USD"], lines
    assert display_width(lines[head+3]) == display_width(lines[head]), lines
    totals = lines[head+6:head+9]
    assert [line.split() for line in totals] == [
        ["Posted", "585.00", "USD"], ["Net", "applied", "0.00", "USD"],
        ["Outstanding", "585.00", "USD"]], lines
    assert all(display_width(line) == display_width(lines[head]) for line in totals), lines
    assert "配送" in lines[head+2] and "195.00 USD" in lines[head+2], lines
    assert bill.count(b"Commands for Expenses:Office Supplies") == 1 and b"examining entry" not in bill, bill
    sample.write_text(xml.replace("Yoyodyne, Inc.", "配送 Cafe\u0301"))
    commands = b"vendor 000001\rstatement all\r99\rq\r"
    result = transcript(commands, source=sample, LC_ALL="C.UTF-8", NO_COLOR="1")
    lines = result.decode().splitlines()
    head = next(i for i, line in enumerate(lines) if line.startswith("Date ") and "Type" in line)
    assert "配送" in lines[head+2], lines
    assert len(set(map(display_width, lines[head:head+4]))) == 1, lines
    narrow = transcript(commands, columns=30, source=sample, LC_ALL="C.UTF-8", NO_COLOR="1")
    assert narrow.split(b"[All dates]", 1)[1].count(b"Balance  585.00 USD") == 2, narrow
print("Terminal checks passed.")
