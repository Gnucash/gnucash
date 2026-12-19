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
        for needle in expected:
            assert needle in result, (needle, result[-1600:])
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


def test_links():
    out = run(CUSTOMER, "verbose\ninvoice 000001\nfollow entry\nfollow posting\nhelp\nfollow invoice",
              "Showing the posting for the entire document.", "follow document | follow invoice",
              "AReceivable  Amount 1.94 AUD")
    assert out.count("You are examining Invoice 000001") == 2, out
    run(CUSTOMER, "invoice 000001\nfollow posting\n1\nfollow invoice\nexamine entry 1",
        "You are examining a split", "You are examining entry 1 on Invoice 000001")
    run(draft(BOOK), "bill yoyo1\nentry 1\nfollow posting\nwhere am I?",
        "has no posting transaction", "entry 1 on Bill yoyo1")
    run(two_bills(), "verbose\nbill yoyo1\nshow payments\n1\nfollow bill\n2",
        "Which document would you like to examine?", "You are examining Bill yoyo2")


def tests():
    test_links()
    run(CUSTOMER, "invoice 000001\nexamine 1\nwhere am I?\nhelp\ngo to account\nback\nup",
        "You are examining entry 1 on Invoice 000001", "Discount 0.06 AUD",
        "The assigned account is Income.", "Actions for entry", "You are in Income")
    run(BOOK, "bill yoyo1\nshow entries\nexamine entry 1\nlook\ngo to owner",
        "You are examining entry 1 on Bill yoyo1", "Action: Material",
        "The assigned account is Expenses:Office Supplies.", "You are viewing Vendor 000001")
    run(draft(BOOK), "bill yoyo1\nentry 2\nentry 1\ngo to document",
        "No such entry", "You are examining entry 1 on Bill yoyo1", "unposted draft")

    vendor = run(BOOK, "vendor 000001\nhelp", "list their bills and payments")
    assert "open invoices" not in vendor, vendor
    draft_help = run(draft(BOOK), "bill yoyo1\n?", "show its lines")
    assert "when was it paid?" not in draft_help and "show payments" not in draft_help, draft_help
    run(BOOK, "vendors\nsupplier 000001\nshow their bills\nbills from yoyodyne\n"
        "how much do i owe yoyodyne\nshow their balance\nshow statement\nbills\noverdue bills\n"
        "open bills\nbill yoyo1\nshow its lines\ndue date\nis it paid\nshow payments\n"
        "when was it paid\nshow owner\nclear selection\nshow lines",
        "Yoyodyne", "Net open  585.00 USD", "Opening  585.00 USD", "Closing  585.00 USD",
        "Fuzzy Dice", "Qty 300", "Total 585.00 USD", "Due 2018-02-23",
        "No allocations recorded", "Select a document by number first")
    run(CUSTOMER, "customers\ncustomer 000001\nshow their invoices\ninvoices\ninvoices for customer-name\n"
        "how much does customer-name owe me\noverdue invoices\nopen invoices\ninvoice 000001\nshow lines",
        "Customer 000001", "Net open  1.94 AUD", "Invoice 000001", "entry-desc")
    run(draft(CUSTOMER), "draft invoices", "Invoice 000001", "Draft")
    run(draft(BOOK), "draft bills", "Bill yoyo1", "Draft")
    run(BOOK.replace("2018-02-23 08:00:00", STAMP+" 10:59:00"),
        "bills due this week\noverdue bills", "Bill yoyo1", "No matching documents.")
    run(CUSTOMER.replace("2025-02-14", STAMP), "invoices due this week", "Invoice 000001")
    missing = re.sub(r"<slot>\s*<slot:key>trans-date-due</slot:key>.*?</slot>", "", BOOK, flags=re.S)
    run(missing, "bill yoyo1\ndue date\noverdue bills", "No recorded due date", "Skipped 1")
    # Unallocated vendor payment with an owner-tagged lot and no invoice.
    spare = "e"*32
    extra = f"""<gnc:lot version="2.0.0"><lot:id type="guid">{spare}</lot:id>
<lot:slots><slot><slot:key>gncOwner</slot:key><slot:value type="frame">
<slot><slot:key>owner-type</slot:key><slot:value type="integer">4</slot:value></slot>
<slot><slot:key>owner-guid</slot:key><slot:value type="guid">{VENDOR}</slot:value></slot>
</slot:value></slot></lot:slots></gnc:lot>"""
    tagged = BOOK.replace("</act:lots>", extra+"</act:lots>", 1)
    run(insert(tagged, payment(10000, lot=spare)), "vendor 000001\nshow their balance\nshow statement",
        "Unallocated lot", "-100.00 USD", "Net open  485.00 USD", "Closing  485.00 USD")
    # Transfer an existing prepayment into the invoice lot without a cash leg.
    offset = payment(10000, 2, bank=AP).replace("</split:account></trn:split>",
        f'</split:account><split:lot type="guid">{spare}</split:lot></trn:split>')
    applied = insert(tagged, payment(10000, lot=spare) + offset)
    run(applied, "bill yoyo1\nshow payments\nshow their balance", "Lot offset",
        "Remaining  485.00 USD", "Net open  485.00 USD")
    partial = insert(BOOK, payment(20000))
    run(partial, "bill yoyo1\nshow payments\nshow statement", "Bank/cash payment",
        "Remaining  385.00 USD", "Not fully settled", "Closing  385.00 USD")
    run(insert(partial, payment(38500, 2)), "bill yoyo1\nwhen was it paid\nopen bills",
        "Remaining  0.00 USD", "Settled by bank/cash on", "No matching documents.")
    run(insert(BOOK, payment(58500, bank="d667e8254fca42a5a0d8445b157f1ead")),
        "bill yoyo1\nwhen was it paid", "Other allocation", "Cash settlement date not established")
    vendor = re.search("<gnc:GncVendor .*?</gnc:GncVendor>", BOOK, re.S).group()
    second = vendor.replace(VENDOR, "a"*32).replace("000001</vendor:id>", "000002</vendor:id>")
    run(BOOK.replace(vendor, vendor+second), "bill yoyo1\nvendor yoyodyne\nshow lines",
        "Ambiguous owner", "000002", "Select a document by number first")
    job = f"""<gnc:GncJob version="2.0.0"><job:guid type="guid">{'b'*32}</job:guid>
<job:id>J123</job:id><job:name>Renovation</job:name>
<job:owner version="2.0.0"><owner:type>gncVendor</owner:type>
<owner:id type="guid">{VENDOR}</owner:id></job:owner><job:active>1</job:active></gnc:GncJob>"""
    assignment = BOOK.replace("gncVendor</owner:type>", "gncJob</owner:type>").replace(
        VENDOR+"</owner:id>", "b"*32+"</owner:id>")
    run(insert(assignment, job), "jobs\njob J123\nshow owner\nshow their bills\nbills from yoyodyne",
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
    reply = run(insert(voucher, employee), "employees\nemployee E123\nexpense vouchers\nvoucher yoyo1\nshow lines",
                "Test Clerk", "Employee E123", "Fuzzy Dice")
    assert "hidden@example.org" not in reply
    credit = BOOK.replace("<slot:key>credit-note</slot:key>\n      <slot:value type=\"integer\">0",
                          "<slot:key>credit-note</slot:key>\n      <slot:value type=\"integer\">1")
    credit = credit.replace(">58500/100<", ">TEMP<").replace(">-58500/100<", ">58500/100<")
    credit = credit.replace(">TEMP<", ">-58500/100<").replace(">300000000/1000000<", ">-300000000/1000000<")
    run(credit, "credit notes\ncredit note yoyo1\nis it paid\nshow their balance",
        "Unapplied credit 585.00 USD", "Net open  -585.00 USD")


if __name__ == "__main__":
    tests()
    print("Business session checks passed.")
