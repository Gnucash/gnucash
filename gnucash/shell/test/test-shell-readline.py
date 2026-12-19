"""POSIX terminal checks. Pass gnucash-cli and --readline if installed."""
# SPDX-License-Identifier: GPL-2.0-or-later
import os
from pathlib import Path
import pty
import select
import subprocess
import sys
import tempfile
import time

cli = Path(sys.argv[1]).resolve()
book = Path(__file__).resolve().parents[3] / "doc/examples/reg_doc_example.gnucash"
editing = "--readline" in sys.argv[2:]
with tempfile.TemporaryDirectory() as tmp:
    history = Path(tmp) / "history"
    env = dict(os.environ, TERM="xterm", LC_ALL="C", INPUTRC=os.devnull,
               GUILE_HISTORY=str(history), HOME=tmp)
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
            os.write(master, b"go into Expenses:Auto:Gas\r")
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
            assert not out.endswith(b"\n\n"), out
            assert out.count(b"Actions for account") == (2 if editing else 1), out
            assert b"Gas> " not in out and b"go into Expenses:Auto:Gas" not in out, out
            assert not history.exists()
        finally:
            if proc.poll() is None:
                proc.kill()
            os.close(slave)
            os.close(master)
print("Terminal checks passed.")
