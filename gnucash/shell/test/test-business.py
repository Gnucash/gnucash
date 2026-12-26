"""Run under the build environment with the path to gnucash-cli."""
# SPDX-License-Identifier: GPL-2.0-or-later
import datetime
from pathlib import Path
import os
import re
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[3]
XML = ROOT / "libgnucash/backend/xml/test/test-files"
BOOK = (XML / "load-save/sample1.gnucash").read_text()
CUSTOMER = (XML / "xml-contents/xml-datafile.gnucash").read_text()
CLI = Path(sys.argv[1]).resolve()
AP = "81438d8393264c71bb965baa171c5ffe"
LOT = "c35d998d200a4fed97c0a4b61c285d49"
BANK = "547d8ff75f4347e3b3607c40b40a3fef"
VENDOR = "c48cb82168c44c179316d8befe6634e2"
TODAY = datetime.date.today()
STAMP = str(TODAY)


def run(xml, commands, *expected):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "business.gnucash"
        path.write_text(xml)
        p = subprocess.run([CLI, "--shell", path], cwd=tmp, capture_output=True,
                           input=(commands + "\nquit\n").encode(), timeout=30,
                           env=dict(os.environ, LC_ALL="C"))
        err = p.stderr.decode(errors="replace")
        result = p.stdout.decode()
        assert p.returncode == 0, err[-1200:]
        assert "Unknown command" not in result, result
        assert "Backtrace:" not in err and "ERROR <gnc.engine>" not in err, err[-1500:]
        assert path.read_text() == xml and list(Path(tmp).iterdir()) == [path]
        # Statement balances are padded to the amount column.
        text = re.sub(r"^(Opening|Closing) +", r"\1  ", result, flags=re.M)
        for needle in expected:
            assert needle in text, (needle, result[-1600:])
        return result


def payment(amount, index=1, bank=BANK, lot=LOT):
    def split(account, value, n, link=""):
        return f"""<trn:split>
<split:id type="guid">{n:032x}</split:id><split:reconciled-state>n</split:reconciled-state>
<split:value>{value}/100</split:value><split:quantity>{value}/100</split:quantity>
<split:account type="guid">{account}</split:account>{link}</trn:split>"""
    n = 100 + 3 * index
    link = f'<split:lot type="guid">{lot}</split:lot>'
    return f"""<gnc:transaction version="2.0.0">
<trn:id type="guid">{n:032x}</trn:id>
<trn:currency><cmdty:space>CURRENCY</cmdty:space><cmdty:id>USD</cmdty:id></trn:currency>
<trn:date-posted><ts:date>{STAMP} 10:59:00 +0000</ts:date></trn:date-posted>
<trn:date-entered><ts:date>{STAMP} 10:59:00 +0000</ts:date></trn:date-entered>
<trn:description>Settlement {index}</trn:description>
<trn:splits>{split(AP, amount, n+1, link)}{split(bank, -amount, n+2)}</trn:splits>
</gnc:transaction>"""


def insert(xml, content):
    return xml.replace("<gnc:GncEntry ", content + "\n<gnc:GncEntry ", 1)


def draft(xml):
    return re.sub(r"<invoice:posted>.*?</invoice:posted>|<invoice:post(txn|lot|acc) .*?</invoice:post\1>",
                  "", xml, flags=re.S)


def two_bills():
    # Copy the posted document, its lot, line and posting with distinct GUIDs.
    tags = ("lot", "transaction", "GncEntry", "GncInvoice")
    blocks = [re.findall(fr"<gnc:{tag} .*?</gnc:{tag}>", BOOK, re.S)[-1] for tag in tags]
    ids = re.findall(r'<(?:lot:id|trn:id|split:id|entry:guid|invoice:guid) type="guid">([0-9a-f]+)',
                     "".join(blocks))
    replacements = {guid: f"{n:032x}" for n, guid in enumerate(ids, 500)}
    xml = BOOK
    for block in blocks:
        duplicate = block.replace("yoyo1", "yoyo2")
        for guid, other in replacements.items():
            duplicate = duplicate.replace(guid, other)
        xml = xml.replace(block, block + "\n" + duplicate)
    first = payment(10000)
    extra = re.search(r"<trn:split>.*?</trn:split>", payment(5000, 2, lot=replacements[LOT]), re.S)[0]
    txn = first.replace("-10000/100", "-15000/100").replace("</trn:splits>", extra + "</trn:splits>")
    return insert(xml, txn)


def add_links(xml):
    slot = '<slot><slot:key>assoc_uri</slot:key><slot:value type="string">{}</slot:value></slot>'
    xml = xml.replace('<trn:description>Yoyodyne, Inc.</trn:description>\n  <trn:slots>',
                      '<trn:description>Yoyodyne, Inc.</trn:description>\n  <trn:slots>' +
                      slot.format("receipts/office-supplies.pdf"))
    return xml.replace('<invoice:slots>', '<invoice:slots>' + slot.format("https://example.org/bills/yoyo1"))


def test_links():
    linked = run(add_links(BOOK), "account Expenses:Office Supplies\n1\nbill",
                 "This transaction is linked to Bill yoyo1 for Vendor 000001", "Document link  https://example.org/bills/yoyo1")
    assert linked.count("Transaction document link  receipts/office-supplies.pdf") == 1, linked
    assert linked.count("Bill yoyo1 link  https://example.org/bills/yoyo1") == 1, linked
    assert "Transactions" in linked and linked.count("This transaction is linked to Bill yoyo1") == 1
    run(BOOK, "set verbosity superbrief\nbill yoyo1\nposting", "[bill] Bill yoyo1")
    # Both allocations hit the same account in the same transaction.
    linked = run(two_bills(), "bill yoyo1\n2\nback\nbill yoyo2\n2",
                 "linked to Bill yoyo1", "linked to Bill yoyo2")
    assert re.findall(r"^\[\d+\]\* +Liabilities:Accounts Payable +n +([\d.]+) USD",
                      linked, re.M) == ["100.00", "50.00"], linked
    out = run(CUSTOMER, "set verbosity verbose\ninvoice 000001\nposting\nwhere\nhelp\ninvoice",
              "Linked document",
              "AReceivable")
    assert out.count("You are examining Invoice 000001") == 2, out
    assert out.count("You are examining the transaction") == 2, out
    assert out.count("This transaction is linked to Invoice 000001 for Customer 000001") == 2, out
    local = out.split("Commands for ", 1)[1].split("Global Commands", 1)[0]
    assert re.search(r"^  invoice +", local, re.M) and not re.search(r"^  document +", local, re.M), local
    run(CUSTOMER, "invoice 000001\nposting\n1\nback\ninvoice\n1",
        "You are in Income", "linked to Invoice 000001")
    run(draft(BOOK), "bill yoyo1\nhelp\n1",
        "Commands for Bill yoyo1", "You are in Expenses:Office Supplies")
    restored = run(two_bills(), "bill yoyo1\n2\nbill\nlook\nhelp\n1\nwhere",
                   "Which document would you like to examine?", "Open account", "You are in ")
    assert restored.count("]*  Liabilities:Accounts Payable") == 2, restored
    assert "Show all splits" not in restored, restored
    run(two_bills(), "set verbosity verbose\nbill yoyo1\n2\nbill\n2",
        "Which document would you like to examine?", "You are examining Bill yoyo2")


def test_document_order():
    # Give the second bill an earlier posting date despite its higher ID.
    xml = two_bills()
    second = re.findall(r"<gnc:GncInvoice .*?</gnc:GncInvoice>", xml, re.S)[-1]
    xml = xml.replace(second, second.replace("2010-12-07", "2010-12-05"))
    out = run(xml, "vendor 000001\nperiod 2010-12\nbills\nback\ndocuments 2010-12-01 2010-12-31\n1")
    assert re.findall(r"^\[\d+\] 2010-12-0[57]  Bill (yoyo[12])", out, re.M) == ["yoyo2", "yoyo1"] * 4, out
    assert "You are examining Bill yoyo2" in out, out

    # Seven drafts with the same owner, in arbitrary input order.
    xml = draft(CUSTOMER)
    invoice = re.search(r"<gnc:GncInvoice .*?</gnc:GncInvoice>", xml, re.S)[0]
    copies = []
    for n in (3, 6, 2, 7, 1, 5, 4):
        item = re.sub(r'(?<=<invoice:guid type="guid">)[a-f0-9]{32}', f"{n+600:032x}", invoice)
        copies.append(item.replace("2025-02-01", f"2025-02-0{n}"))
    out = run(xml.replace(invoice, "\n".join(copies)), "customer 000001\ninvoices status draft")
    days = re.findall(r"^\[\d+\] 2025-02-0(\d)  Invoice", out, re.M)
    assert days == list("12345671234567"), out
    out = run(CUSTOMER, "invoices status draft\nperiod 2025-02\n>\n<")
    assert out.count("No matching documents.") == 4 and "Invoice 000001" not in out, out
    out = run(CUSTOMER, "invoices status posted\nperiod 2025-02\n>\n<<")
    assert out.count("Invoice 000001") == 3 and "2025-03-01 through 2025-03-31" in out, out


def test_collection_commands():
    menu = run(BOOK, "bills date 2000-01-01 2000-01-31\nhelp", "vendors [", "bills [")
    assert all(k + " [" not in menu for k in ("employees", "vouchers", "invoices", "credits")), menu
    menu = run(draft(CUSTOMER), "help", "customers [", "invoices [")
    assert "bills [" not in menu, menu
    run(BOOK, "bill OyO", "You are examining Bill yoyo1")
    run(CUSTOMER, "inv 001", "You are examining Invoice 000001")
    run(BOOK, "bill missing", "No matching document.")
    overlap = two_bills().replace("yoyo2", "AB-yoyo1-CD")
    out = run(overlap, "bill YOYO1\n1\nback\n2", "Ambiguous document")
    assert sorted(re.findall(r"You are examining Bill ([\w-]+)", out)) == ["AB-yoyo1-CD", "yoyo1"], out
    for key in ("overdue", "2026-01-01", "today"):
        xml = CUSTOMER.replace("<invoice:id>000001", "<invoice:id>" + key)
        run(xml, "inv " + key, "You are examining Invoice " + key)
    out = run(CUSTOMER, "inv date 2000-01-01 2000-12-31\ninv\n"
              "inv date 2025-02-01 2025-02-01\ninv status open\ninv 000001\n1",
              "Invoice 000001", "You are in Income")
    assert out.count("No matching documents.") == 1, out
    assert out.count("[1] 2025-02-01  Invoice 000001") == 3, out
    run(BOOK, "ven\nven 000001\nbil status open\nbil yoyo1", "You are examining Bill yoyo1")


def tests():
    test_collection_commands()
    test_document_order()
    test_links()
    run(BOOK, "bill yoyo1\ndebug rows\nvendor\ndebug\nback\n1",
        "[1] entry  2010-12-07  Fuzzy Dice", "source document", "You are in Expenses:Office Supplies")
    run(CUSTOMER, "invoice 000001\nhelp\naccounts\nback\ncustomers\n1\ninvoices\n1\n"
        "find nonexistent\nback\ncus 000001\nacc Income\ninv 000001\ncus",
        "Commands for Invoice 000001", "customers [", "invoices [", "accounts [", "No matching transactions.",
        "You are in Income", "You are viewing Customer 000001")
    run(CUSTOMER, "invoice 000001\n1\nwhere\nback\nhelp",
        "entry-desc  Income  Qty", "Discount 0.06 AUD", "Commands for Invoice 000001", "You are in Income")
    run(BOOK, "bill yoyo1\n1\nback\nvendor",
        "Action: Material", "You are in Expenses:Office Supplies", "You are viewing Vendor 000001")
    run(draft(BOOK), "bill yoyo1\n2\n1\nback",
        "Choose a listed number", "You are in Expenses:Office Supplies", "unposted draft")

    # The bill's posted date and its ledger transaction date differ in this fixture.
    run(BOOK, "vendor 000001\nperiod 2010-11\nbills date 2010-11-01 2010-11-30\nback\n>\n"
        "statement 2018-02-01 2018-02-28\nset",
        "No documents.", "No matching documents.", "[Date filter] 2010-12-01 through 2010-12-31",
        "2010-12-07  Bill yoyo1", "Closing  585.00 USD", "2010-12-01 through 2010-12-31")
    # Statements use ledger dates independently of the owner's document month.
    statement = run(BOOK, "vendor 000001\nperiod 2010-11\nstatement\n>\n<<\ndocuments",
                    "2018-03-01 through 2018-03-31", "Opening  585.00 USD")
    assert statement.count("2018-02-01 through 2018-02-28") == 2, statement
    assert statement.endswith("Open 585.00 USD\n"), statement
    vendor = run(BOOK, "vendor 000001\nhelp", "bills [<id> | status <status> | date <period>]")
    assert "invoices [<id>" not in vendor, vendor
    draft_help = run(draft(BOOK), "bill yoyo1\nhelp", "Open line account")
    assert "Settlements" not in draft_help and "Posting transaction" not in draft_help
    run(BOOK, "vendors\nvendor 000001\ndocuments\nbalance\nstatement\nbills\nbills status overdue\n"
        "bills status open\nbill yoyo1\nvendor\nhome",
        "Yoyodyne", "Net open  585.00 USD", "Opening  0.00 USD", "Closing  585.00 USD",
        "Fuzzy Dice  Expenses:Office Supplies  Qty 300", "Total 585.00 USD", "Due 2018-02-23",
        "No allocations recorded")
    run(CUSTOMER, "customers\ncustomer 000001\ninvoices\nback\nbalance\ninvoices status overdue\n"
        "invoices status open\ninvoice 000001",
        "Customer 000001", "Net open  1.94 AUD", "Invoice 000001", "entry-desc")
    run(draft(CUSTOMER), "invoices status draft", "Invoice 000001", "Draft")
    run(draft(BOOK), "bills status draft", "Bill yoyo1", "Draft")
    run(BOOK.replace("2018-02-23 08:00:00", STAMP+" 10:59:00"),
        "bills status week\nbills status overdue", "Bill yoyo1", "No matching documents.")
    run(CUSTOMER.replace("2025-02-14", STAMP), "invoices status week", "Invoice 000001")
    missing = re.sub(r"<slot>\s*<slot:key>trans-date-due</slot:key>.*?</slot>", "", BOOK, flags=re.S)
    run(missing, "bill yoyo1\nhome\nbills status overdue", "No recorded due date", "Skipped 1")
    # Unallocated vendor payment with an owner-tagged lot and no invoice.
    spare = "e"*32
    extra = f"""<gnc:lot version="2.0.0"><lot:id type="guid">{spare}</lot:id>
<lot:slots><slot><slot:key>gncOwner</slot:key><slot:value type="frame">
<slot><slot:key>owner-type</slot:key><slot:value type="integer">4</slot:value></slot>
<slot><slot:key>owner-guid</slot:key><slot:value type="guid">{VENDOR}</slot:value></slot>
</slot:value></slot></lot:slots></gnc:lot>"""
    tagged = BOOK.replace("</act:lots>", extra+"</act:lots>", 1)
    run(insert(tagged, payment(10000, lot=spare)), "vendor 000001\nbalance\nstatement",
        "Unallocated lot", "-100.00 USD", "Net open  485.00 USD", "Closing  485.00 USD")
    # An independent EUR prepayment must not reduce the USD invoice balance.
    payable = next(a for a in re.findall(r"<gnc:account .*?</gnc:account>", BOOK, re.S) if AP in a)
    euro_id = "f" * 32
    euro = payable.replace(AP, euro_id).replace("USD", "EUR").replace("Accounts Payable", "Euro Payable")
    euro = re.sub(r"<act:lots>.*?</act:lots>", f"<act:lots>{extra}</act:lots>", euro, flags=re.S)
    currencies = BOOK.replace(payable, payable + "\n" + euro)
    eur_payment = payment(10000, lot=spare).replace(AP, euro_id)
    run(insert(currencies, eur_payment), "vendor 000001\nstatement all",
        "Closing  585.00 USD", "Closing  -100.00 EUR", "-100.00 EUR  -100.00 EUR")
    # Transfer an existing prepayment into the invoice lot without a cash leg.
    offset = payment(10000, 2, bank=AP).replace("</split:account></trn:split>",
        f'</split:account><split:lot type="guid">{spare}</split:lot></trn:split>')
    applied = insert(tagged, payment(10000, lot=spare) + offset)
    run(applied, "bill yoyo1\nvendor\nbalance", "Lot offset",
        "Outstanding  485.00 USD", "Net open  485.00 USD")
    partial = insert(BOOK, payment(20000))
    brief = run(partial, "bills date last-week\nset verbosity superbrief\nbill yoyo1\n2",
        "Due 2018-02-23", "Posted  585.00 USD", "Net applied  200.00 USD",
        "Total  585.00 USD", "Outstanding  385.00 USD", "Payment splits and allocations",
        "[2] " + STAMP, "Amount 200.00 USD", "[bill] Bill yoyo1")
    assert brief.count("Due 2018-02-23") == 1, brief
    statement = run(partial, "vendor 000001\nstatement all")
    lines = statement.splitlines()[-5:]
    assert lines[0].split() == ["Date", "Document", "Type", "Description", "Amount", "Balance"], lines
    assert len(set(map(len, lines))) == 1, lines
    assert lines[1].split() == ["Opening", "0.00", "USD"]
    assert lines[2].split()[-4:] == ["585.00", "USD", "585.00", "USD"], lines
    assert lines[3].split()[-4:] == ["-200.00", "USD", "385.00", "USD"]
    assert lines[4].split() == ["Closing", "385.00", "USD"]
    for label, first, second in (("Document", "Bill yoyo1", "Bill yoyo1"),
                                 ("Type", "Document posting", "Bank/cash payment"),
                                 ("Description", "Yoyodyne", "Settlement")):
        assert lines[0].index(label) == lines[2].index(first) == lines[3].index(second), lines
    recent = run(partial, f"vendor 000001\nstatement {STAMP} {STAMP}")
    assert recent.splitlines()[-3].split() == ["Opening", "585.00", "USD"], recent
    assert recent.splitlines()[-2].split()[-4:] == ["-200.00", "USD", "385.00", "USD"], recent
    mixed = run(partial, "bill yoyo1\n1\nnext\nprevious\nback\nup\npayments\n1\nback",
                "You are in Expenses:Office Supplies", "You came here from Bill yoyo1")
    assert mixed.count("Outstanding  385.00 USD") == 2, mixed
    assert mixed.count("]*  Liabilities:Accounts Payable") == 2, mixed
    assert mixed.count("[1] " + STAMP + "  Bank/cash payment") == 3, mixed
    run(draft(BOOK), "bill yoyo1", "Outstanding  Unposted")
    run(partial, "bill yoyo1\nvendor\nstatement all", "Bank/cash payment",
        "Outstanding  385.00 USD", "Not fully settled", "Closing  385.00 USD")
    run(insert(partial, payment(38500, 2)), "bill yoyo1\nhome\nbills status open",
        "Outstanding  0.00 USD", "Net applied  585.00 USD", "Settled by bank/cash on", "No matching documents.")
    run(insert(BOOK, payment(60000)), "bill yoyo1\nvendor\nstatement all",
        "Net applied  600.00 USD", "Remaining credit  15.00 USD", "Excess credit.", "Closing  -15.00 USD")
    mixed_close = run(insert(partial, payment(38500, 2, bank="d667e8254fca42a5a0d8445b157f1ead")),
                      "bill yoyo1", "Bank/cash payment", "Other allocation", "Outstanding  0.00 USD",
                      "Cash settlement date not established")
    assert "Settled by bank/cash on" not in mixed_close, mixed_close
    run(insert(BOOK, payment(58500, bank="d667e8254fca42a5a0d8445b157f1ead")),
        "bill yoyo1", "Other allocation", "Cash settlement date not established")
    vendor = re.search("<gnc:GncVendor .*?</gnc:GncVendor>", BOOK, re.S).group()
    second = vendor.replace(VENDOR, "a"*32).replace("000001</vendor:id>", "000002</vendor:id>")
    overlap = second.replace("000002</vendor:id>", "AB000001C</vendor:id>")
    run(BOOK.replace(vendor, vendor+overlap), "vendor 000001", "Ambiguous owner", "AB000001C")
    empty = run(BOOK.replace(vendor, vendor+second), "vendor 000002\nhelp", "Commands for Vendor 000002")
    assert "bills [" in empty, empty
    run(BOOK.replace(vendor, vendor+second), "bill yoyo1\nhome\nvendor yoyodyne\nhelp",
        "Ambiguous owner", "000002", "Commands for Book")
    job = f"""<gnc:GncJob version="2.0.0"><job:guid type="guid">{'b'*32}</job:guid>
<job:id>J123</job:id><job:name>Renovation</job:name>
<job:owner version="2.0.0"><owner:type>gncVendor</owner:type>
<owner:id type="guid">{VENDOR}</owner:id></job:owner><job:active>1</job:active></gnc:GncJob>"""
    assignment = BOOK.replace("gncVendor</owner:type>", "gncJob</owner:type>").replace(
        VENDOR+"</owner:id>", "b"*32+"</owner:id>")
    run(insert(assignment, job), "vendor 000001\nbills\nhome\njobs\njob J123\nowner\nbills",
        "Job J123", "Renovation / Vendor 000001", "Bill yoyo1")
    employee = f"""<gnc:GncEmployee version="2.0.0">
<employee:username>staff</employee:username><employee:guid type="guid">{'d'*32}</employee:guid>
<employee:id>E123</employee:id><employee:addr version="2.0.0"><addr:name>Test Clerk</addr:name>
<addr:email>hidden@example.org</addr:email></employee:addr><employee:active>1</employee:active>
<employee:workday>8/1</employee:workday><employee:rate>11/1</employee:rate>
<employee:currency><cmdty:space>CURRENCY</cmdty:space><cmdty:id>USD</cmdty:id></employee:currency>
</gnc:GncEmployee>"""
    voucher = BOOK.replace("gncVendor</owner:type>", "gncEmployee</owner:type>").replace(
        VENDOR+"</owner:id>", "d"*32+"</owner:id>")
    menu = run(insert(BOOK, employee), "help", "employees [")
    assert "vouchers [" not in menu, menu
    reply = run(insert(voucher, employee), "employees\nemployee E123\nvouchers\nvoucher yoyo1",
                "Test Clerk", "Employee E123", "Fuzzy Dice")
    assert "hidden@example.org" not in reply
    credit = BOOK.replace("<slot:key>credit-note</slot:key>\n      <slot:value type=\"integer\">0",
                          "<slot:key>credit-note</slot:key>\n      <slot:value type=\"integer\">1")
    credit = credit.replace(">58500/100<", ">TEMP<").replace(">-58500/100<", ">58500/100<")
    credit = credit.replace(">TEMP<", ">-58500/100<").replace(">300000000/1000000<", ">-300000000/1000000<")
    run(credit, "credits\ncredit yoyo1\nvendor\nbalance",
        "Remaining credit  585.00 USD", "Unapplied credit 585.00 USD", "Net open  -585.00 USD")


if __name__ == "__main__":
    tests()
    print("Business session checks passed.")
