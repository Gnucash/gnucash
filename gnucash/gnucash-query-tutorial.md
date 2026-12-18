# Exploring a GnuCash book from the command line

The shell opens a book once in read-only mode. You can search, inspect an
object and follow its relationships. Restart the shell to see outside changes.

## 1. Find a transaction

Start with the register example.

```sh
gnucash-cli --query doc/examples/reg_doc_example.gnucash
```

At the prompt, type `t car repair`. You can enter multiword searches without
quotes. Search is case-insensitive.

```text
gnc> t car repair
1   2001-05-28   Car Repair
```

Type `sh 1` to expand the first match. The examples use spaces for alignment
and omit some GUIDs. Actual fields are tab-separated.

```text
gnc/t> sh 1
2001-05-28   Car Repair
  Expenses:Auto:Repair and Maintenance   Amount 450.00 USD    Value 450.00 USD
  Expenses:Auto:Gas                      Amount 50.00 USD     Value 50.00 USD
  Assets:Current Assets:Checking Account Amount -500.00 USD   Value -500.00 USD
```

The two expenses add up to the withdrawal. For a real book, try
`t insurance` and use `sh N` on the row you want.

### Reading Amount and Value

**Amount** uses the split account's commodity and precision. **Value** uses
the parent transaction's currency. The values balance across the transaction.
Adding amounts across different commodities has no accounting meaning.

For example, a test copy with an AUD checking account and a USD transaction
shows the following split.

```text
Amount -750.00 AUD    Value -500.00 USD
```

Both numbers come from the stored split. The shell performs no currency
conversion. A stock split can likewise show shares under Amount and currency
under Value. GnuCash formats separators according to your locale and prints
the commodity code so different dollar currencies are easy to distinguish.

## 2. Follow an account into its register

Enter these commands in the same session.

```text
a checking account
s @1
```

The first command searches all account paths. The second asks for the splits
of account number 1. In this sample the split list is as follows.

```text
1   2001-05-27   Opening Balance   Assets:Current Assets:Checking Account    500000/100
2   2001-05-28   Car Repair        Assets:Current Assets:Checking Account    -50000/100
```

Each split includes its parent's posted date and description, the account,
the exact amount and any memo. Lists retain the engine's fractions.
`sh 2` formats the second row, so `-50000/100` appears as `-500.00 USD`.

Now try these three commands in order.

```text
sh 2
k 2
t @2
```

1. `sh 2` shows the split's amount, value, reconciliation flag and GUID.
2. `k 2` prints its key-value pairs (KVPs). A blank frame is normal.
3. `t @2` follows the split to its parent transaction. Use `sh 1` to see
   all three splits again.

**There is one numbered result list.** A search or traversal replaces it,
even when it returns no matches. `show` and `slots` preserve it. Numbers start
at 1 and are local to the latest list. An unqualified search starts again
from the whole book.

The prompt records the route, for example `gnc/a:Checking Account/s>`.
It does not restrict the next search. To restrict a search, supply `@N`.
For example, `a checking account` followed by `t @1 repair` finds transactions
in that account whose descriptions contain “repair”. The command
`s @1 repair` searches split **memos** instead.

Transactions, payments, splits and business documents are ordered by
posting day, oldest first. Ties use the GUID. Unposted documents come last.
Other collections follow engine traversal order.

## 3. Inspect a vendor bill

Exit with `q` and open the business example.

```sh
gnucash-cli --query libgnucash/backend/xml/test/test-files/load-save/sample1.gnucash
```

```text
v yoyo
b @1
sh 1
```

The first search finds Yoyodyne, Inc. The next finds its bills. The detail
view includes the document total, outstanding balance, tax and entry descriptions.

```text
2010-12-07   Bill yoyo1 Yoyodyne, Inc.   585.00 USD   Outstanding 585.00 USD
  Tax 0.00 USD
  Fuzzy Dice
```

Follow the bill to its line items and inspect the first one.

```text
en @1
sh 1
```

```text
Fuzzy Dice   Qty 300   Expenses:Office Supplies 1.95 USD
```

The quantity times the unit price gives the bill total. To move from the
entry back to the bill and then to the posting transaction, use the following.

```text
b @1
t @1
sh 1
```

The document and its posting transaction have separate date fields. The
sample bill is dated 2010-12-07, while its transaction is dated 2018-02-23.
A split row always uses the transaction's posting day.

## 4. Trace a customer payment

With your own book, substitute a customer name and choose the appropriate
row at each step. These commands assume the desired result is first.

```text
cu smith
i @1
sh 1
p @1
sh 1
```

Here `p @1` finds payments associated with the invoice through its lot,
including one-hop legacy lot links. If it returns `(empty)`, there is no
payment row to inspect. A payment may cover several invoices. Its transaction
total does **not** tell you how much was applied to this invoice.

To inspect the underlying lot, start again with the invoice ID.

```text
i 001234
lt @1
sh 1
s @1
```

## 5. Run several commands with one book load

Repeated `-e` arguments share the same result list and session.

```sh
gnucash-cli --query -e 'a checking account' -e 's @1' -e 'sh 2' \
    doc/examples/reg_doc_example.gnucash
```

You can also pipe a script into the shell.

```sh
gnucash-cli --query doc/examples/reg_doc_example.gnucash <<'EOF_QUERY'
# Find the transaction and inspect its splits
t car repair
sh 1
s @1
EOF_QUERY
```

Blank lines and whole-line comments beginning with `#` are ignored. Batch
mode stops on the first error. An empty search is valid, but selecting a
nonexistent row raises an error. Interactive mode lets you correct the
command. With Readline enabled, use the arrow keys or Ctrl+R for history.

## Command reference

| Shortcut | Command | Searches or displays |
| --- | --- | --- |
| `a` | `accounts` | Full account path |
| `t` | `transactions` | Description |
| `s` | `splits` | Memo |
| `p` | `payments` | Payment transaction description |
| `lt` | `lots` | Lot title |
| `cu`, `v`, `emp`, `j` | `customers`, `vendors`, `employees`, `jobs` | ID and name |
| `doc` | `documents` | All business document types, IDs and owner names |
| `i`, `b`, `vo`, `cr` | `invoices`, `bills`, `vouchers`, `credits` | Documents of the selected type |
| `en` | `entries` | Line item description |
| `bt`, `tt` | `terms`, `taxtables` | Name |
| `sh N` | `show N` | Formatted details and GUID |
| `k N` | `slots N` | KVP frame |
| `?` | `help` | Commands and aliases |
| `q` | `quit` | Close the book and exit |

The search syntax is `collection [@N] [text]`. Omitting the text lists all
objects in scope. On a large book, begin with a narrow search. There is no
pager, filter expression language or navigation stack.
