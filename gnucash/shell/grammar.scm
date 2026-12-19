;; SPDX-License-Identifier: GPL-2.0-or-later
;; Pure syntax. Names stay strings and are resolved only against the open book.
(define-module (gnucash shell grammar)
  #:use-module (ice-9 peg)
  #:use-module (ice-9 match)
  #:export (parse-command))

;; Ordered alternatives must consume the whole input. Suppress separators
;; with < and preserve the meaningful nodes with <--.
(define-peg-string-patterns
  "command <- control / compare / entry / link / navigate / debt / inquiry / named / number
   end < !.
   sp < ' '
   control <-- ('help' / '?' / 'look' / 'home' / 'clear selection' / 'back' / 'up'
               / 'go to the other account' / 'follow the payment'
               / 'when did he last pay me' / 'when did she last pay me' / 'when did they last pay me'
               / 'where am i' / 'superbrief' / 'verbose' / 'brief' / 'examine'
               / 'quit' / 'exit' / 'is it paid' / 'when was it paid') end
   compare <-- previous unit end
   previous < 'compare with previous '
   entry <-- entry-prefix number
   entry-prefix < ('examine ' / 'show ' / 'follow ' / 'go to ')? 'entry '
   link <-- link-prefix ('document' / 'invoice' / 'bill' / 'credit note' / 'voucher'
                         / 'owner' / 'posting' / 'entries' / 'entry' / 'account' / 'transaction') end
   link-prefix < ('go to ' / 'follow ') ('the ' / 'its ')?
   navigate <- move (named / number / account)
   move < 'go into ' / 'go ' / 'enter ' / 'examine '
   named <-- target sp text end
   target <-- 'customer' / 'vendor' / 'supplier' / 'employee' / 'job'
            / 'invoice' / 'bill' / 'credit note' / 'voucher'
   account <-- explicit? text end
   explicit < 'account '
   number <-- [0-9]+ end
   text <-- .+
   debt <-- ('how much do i owe ' text / 'how much does ' debtor ' owe me') end
   debtor <-- (!(' owe me' end) .)+
   inquiry <-- (search / request) branch? end
   branch <-- ' including subaccounts'
   finish < end / &branch
   search <-- find term (sp period)? finish
   find < 'find '
   term <-- (!boundary .)+
   boundary < branch end / sp (('from' / 'since' / 'between') (sp / end) / period finish)
   request <-- (verb sp)? (scoped / dated / simple / number) finish / verb finish
   verb <-- 'list' / 'show'
   scoped <-- ('invoices for ' / 'bills from ' !date-start) term (sp period)? end
   date-start < [0-9] / ('last' / 'the' / 'today' / 'yesterday') (sp / end)
   dated <-- period (sp subject)? finish / subject (sp period)? finish
   subject <- personal / its? items / activity
   personal <-- pronoun sp (items / owner-view)
   pronoun < 'his' / 'her' / 'their'
   owner-view <-- 'balance' / 'statement'
   activity <-- its? ('transactions' / 'splits' / 'statement' / 'balance' / 't' / 's')
   its < 'its '
   simple <-- its? ('latest payment' / 'latest' / 'lines' / 'entries' / 'due date' / 'owner'
              / 'accounts' / 'customers' / 'vendors' / 'suppliers' / 'employees' / 'jobs')
   items <-- due / (status sp)? item (joiner item)*
   due <-- item ' due this week'
   joiner < ' and '
   status <-- 'overdue' / 'open' / 'draft' / 'posted' / 'paid'
   item <-- 'invoices' / 'bills' / 'payments' / 'credit notes' / 'expense vouchers' / 'vouchers'

   period <- span / relative
   span <-- start day (to day)? / between day through day
   start < 'from ' / 'since '
   to < ' to '
   between < 'between '
   through < ' and '
   relative <-- 'today' / 'yesterday' / 'last ' count sp counted 's'
              / ('last ' / 'previous ' / 'this ') unit / unit ' to date'
   unit <-- 'week' / 'month' / 'quarter' / 'year'
   counted <-- 'day' / 'week' / 'month' / 'quarter' / 'year'
   count <-- [1-9] digit? digit? digit?
   day <- iso / named-day / special
   special <-- 'today' / 'yesterday'
   iso <-- year dash two dash two
   dash < '-'
   two <-- digit digit
   digit <- [0-9]
   year <-- digit digit digit digit
   named-day <-- last? the? ordinal suffix? sp of-word? month (sp year)?
   last <-- 'last '
   the < 'the '
   of-word < 'of '
   ordinal <-- digit digit?
   suffix <-- 'st' / 'nd' / 'rd' / 'th'
   month <-- [a-z]+")

;; Only closed vocabulary from the grammar is converted to symbols.
(define (kind word)
  (match word
    ((or "supplier" "suppliers" "vendors") 'vendor)
    ("customers" 'customer) ("jobs" 'job) ("employees" 'employee)
    ("invoices" 'invoice) ("bills" 'bill) ("payments" 'payment)
    ((or "expense vouchers" "vouchers") 'voucher)
    ((or "credit note" "credit notes") 'credit)
    ("s" 'splits) ("t" 'transactions)
    (_ (string->symbol word))))

(define (normalize-period node)
  (match node
    (('relative "last " ('count n) ('counted unit) "s")
     (list 'last (string->number n) (kind unit)))
    (('relative ('unit unit) " to date") (list 'this (kind unit)))
    (('relative prefix ('unit unit))
     (if (equal? prefix "this ") (list 'this (kind unit)) (list 'last 1 (kind unit))))
    (('relative day) (list (kind day)))
    (_ node)))

;; Guile groups repeated captures when a repetition has several matches.
(define (item-kinds nodes)
  (match nodes
    (() '())
    ((('item word) . rest) (cons (kind word) (item-kinds rest)))
    ((group) (item-kinds group))))

(define (normalize-subject node)
  (match node
    (('personal subject) (list 'personal (normalize-subject subject)))
    (('items ('due ('item name) _)) (list 'documents 'week (list (kind name))))
    (('items ('status q) . items) (list 'documents (kind q) (item-kinds items)))
    (('items . items) (list 'documents #f (item-kinds items)))
    (('simple (and word (or "customers" "vendors" "suppliers" "employees" "jobs")))
     (list 'owners (kind word)))
    (('simple "entries") 'lines)
    (('simple "latest payment") 'latest-payment)
    (('simple "due date") 'due)
    (((or 'simple 'activity 'owner-view) word) (kind word))))

(define (request-plan verb nodes)
  (define (plan subject when-node)
    (list 'query verb (and subject (normalize-subject subject)) (normalize-period when-node)))
  (match nodes
    (() (plan #f #f))
    ((('number n)) (list 'row (string->number n)))
    ((('scoped prefix ('term name) . tail))
     (list 'scoped (if (equal? prefix "invoices for ") 'customer 'vendor)
           name (and (pair? tail) (normalize-period (car tail)))))
    ((('dated (and p ((or 'span 'relative) . _)) . tail)) (plan (and (pair? tail) (car tail)) p))
    ((('dated subject . tail)) (plan subject (and (pair? tail) (car tail))))
    ((subject) (plan subject #f))))

(define (normalize tree)
  (match tree
    (('inquiry inner) (normalize inner))
    (('inquiry inner ('branch _))
     (let ((plan (normalize inner)))
       (match plan
         ((or ('find _ _) ('query _ (or #f 'transactions 'splits 'latest) _))
          (list 'branch plan))
         (_ #f))))
    (('control (or "quit" "exit")) '(quit))
    (('control (or "help" "?")) '(help))
    (('control "go to the other account") '(other-account))
    (('control "follow the payment") '(follow-payment))
    (('entry ('number n)) (list 'entry (string->number n)))
    (('link name) (list 'follow (kind name)))
    (('control (or "when did he last pay me" "when did she last pay me" "when did they last pay me"))
     '(customer-payment))
    (('control "where am i") '(where))
    (('control "examine") '(look))
    (('control (and mode (or "brief" "superbrief" "verbose"))) (list 'verbosity (kind mode)))
    (('control "clear selection") '(clear))
    (('control (or "is it paid" "when was it paid")) '(settlement))
    (('control word) (list (kind word)))
    (('account ('text name)) (list 'enter 'account name))
    (('named ('target target) ('text name)) (list 'enter (kind target) name))
    (('number n) (list 'row (string->number n)))
    (('debt _ ('text name)) (list 'debt 'vendor name))
    (('debt _ ('debtor name) _) (list 'debt 'customer name))
    (('compare ('unit unit)) (list 'compare unit))
    (('search ('term name) . tail) (list 'find name (and (pair? tail) (normalize-period (car tail)))))
    (('request ('verb verb) . rest) (request-plan (kind verb) rest))
    (('request . rest) (request-plan 'list rest))))

(define (parse-command line)
  (and (<= (string-length line) 4096)
       (let* ((s (string-join (string-tokenize (string-downcase line))))
              (input (if (equal? s "?") s (string-trim-right s #\?))))
         (if (string-null? input) '(empty)
             (let ((m (match-pattern command input)))
               (and m (normalize (peg:tree m))))))))
