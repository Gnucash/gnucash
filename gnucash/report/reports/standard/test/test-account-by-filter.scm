;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-account-by-filter.scm -- Tests for Account By Filter report
;;
;; Copyright (C) 2026 flywire <flywire0@gmail.com>
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 2 of
;; the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; if not, contact:
;;
;; Free Software Foundation           Voice:  +1-617-542-5942
;; 51 Franklin Street, Fifth Floor    Fax:    +1-617-542-2652
;; Boston, MA  02110-1301,  USA       gnu@gnu.org
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-modules (gnucash engine))
(use-modules (gnucash app-utils))
(use-modules (tests test-engine-extras))
(use-modules (gnucash reports standard account-by-filter))
(use-modules (gnucash report stylesheets plain))
(use-modules (gnucash report))
(use-modules (tests test-report-extras))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-64))
(use-modules (tests srfi64-extras))
(use-modules (sxml simple))

;; Report template UUID for "Account By Filter"
(define uuid "7c4e9b2a3f1d4a8e9c6b5d2e7f0a1b3c")

(define (run-test)
  (let* ((runner ((test-runner-factory)))
         (result (test-with-runner runner
                   (test-group-with-cleanup "test-account-by-filter.scm"
                     (test-metadata)
                     (test-account-by-filter)
                     (teardown)))))
    (cond
     ((boolean? result) result)
     ((pair? result) (zero? (or (assq-ref result 'fail) 0)))
     (else (zero? (test-runner-fail-count runner))))))

(define (teardown)
  (gnc-clear-current-session))

(define (options->sxml options test-title)
  (gnc:options->sxml uuid options "test-account-by-filter" test-title))

(define (set-option! options section name value)
  (gnc-set-option (gnc:optiondb options) section name value))

;; Extract plain text from an SXML node, ignoring attributes (@) and NBSPs
(define (sxml-node->text node)
  (cond
   ((string? node) node)
   ((and (pair? node) (eq? (car node) '@)) "")
   ((pair? node)
    (string-concatenate (map sxml-node->text (cdr node))))
   (else "")))

(define (normalize-text str)
  (string-trim-both
   (string-map (lambda (c) (if (char=? c #\xc2) #\space c))
               (string-join (string-tokenize str) " "))))

;; Strip locale-dependent thousands separators for amount assertions
(define (strip-commas str)
  (string-filter (lambda (c) (not (char=? c #\,))) str))

;; Recursive SXML helper: collect elements matching TAG (or list of tags) containing SUBSTR
(define (sxml-find-text node tags substr)
  (let ((tag-list (if (list? tags) tags (list tags))))
    (cond
     ((not (pair? node)) '())
     ((eq? (car node) '@) '())
     ((and (memq (car node) tag-list)
           (string-contains (normalize-text (sxml-node->text node)) substr))
      (list node))
     (else
      (append-map (lambda (child) (sxml-find-text child tag-list substr))
                  (cdr node))))))

;; Collect direct/nested <tr> rows under the first <table>
(define (sxml-table-rows sxml)
  (letrec ((find-table
            (lambda (node)
              (cond
               ((not (pair? node)) #f)
               ((eq? (car node) 'table) node)
               (else (find (lambda (x) x)
                           (map find-table (cdr node)))))))
           (collect-tr
            (lambda (node)
              (cond
               ((not (pair? node)) '())
               ((eq? (car node) 'tr) (list node))
               (else (append-map collect-tr (cdr node)))))))
    (let ((tbl (find-table sxml)))
      (if tbl (collect-tr tbl) '()))))

(define (row-cells row)
  (filter (lambda (child)
            (and (pair? child)
                 (memq (car child) '(td th))))
          (cdr row)))

;; Find a table row whose first cell contains label-substr and return cell texts
(define (find-row-by-label sxml label-substr)
  (let* ((rows (sxml-table-rows sxml))
         (matched
          (find (lambda (row)
                  (let ((cells (row-cells row)))
                    (and (pair? cells)
                         (string-contains (normalize-text (sxml-node->text (car cells)))
                                          label-substr))))
                rows)))
    (and matched
         (map (lambda (cell) (normalize-text (sxml-node->text cell)))
              (row-cells matched)))))

(define (test-metadata)
  (test-group "metadata"
    (let ((template (gnc:find-report-template uuid)))
      (test-assert "report template registered" (record? template))
      (test-equal "report name"
        "Account By Filter"
        (gnc:report-template-name template))
      (test-equal "menu path is Multicolumn"
        (list gnc:menuname-multicolumn)
        (gnc:report-template-menu-path template)))))

(define (test-account-by-filter)
  (let* ((env (create-test-env))
         (account-alist
          (env-create-account-structure-alist
           env
           (list "Root"
                 (list (cons 'type ACCT-TYPE-ROOT))
                 (list "Assets"
                       (list (cons 'type ACCT-TYPE-ASSET))
                       (list "Bank"
                             (list (cons 'type ACCT-TYPE-BANK))))
                 (list "Income"
                       (list (cons 'type ACCT-TYPE-INCOME))
                       (list "Sales"))
                 (list "Expenses"
                       (list (cons 'type ACCT-TYPE-EXPENSE))
                       (list "Fuel")
                       (list "Repairs")
                       (list "ZeroExp")
                       (list "DeepParent"
                             (list "DeepChild"))))))
         (bank        (cdr (assoc "Bank" account-alist)))
         (book        (if (and bank (not (null? bank)))
                          (gnc-account-get-book bank)
                          (gnc-get-current-book)))
         (comm-table  (and book (gnc-commodity-table-get-table book)))
         (currency    (or (and comm-table
                               (or (gnc-commodity-table-lookup comm-table "CURRENCY" "AUD")
                                   (gnc-commodity-table-lookup comm-table "CURRENCY" "USD")))
                          (gnc-default-report-currency)
                          (gnc-default-currency)))
         (sales       (cdr (assoc "Sales" account-alist)))
         (fuel        (cdr (assoc "Fuel" account-alist)))
         (repairs     (cdr (assoc "Repairs" account-alist)))
         (zero-exp    (cdr (assoc "ZeroExp" account-alist)))
         (deep-child  (cdr (assoc "DeepChild" account-alist)))
         (default-options
          (lambda ()
            (let ((options (gnc:make-report-options uuid)))
              (set-option! options "General" "Start Date"
                           (cons 'absolute (gnc-dmy2time64 1 1 2026)))
              (set-option! options "General" "End Date"
                           (cons 'absolute (gnc-dmy2time64 31 12 2026)))
              (set-option! options "Accounts" "Select Accounts to Show"
                           (list sales fuel repairs zero-exp deep-child))
              (set-option! options "Accounts" "Levels of Subaccounts" 3)
              (set-option! options "General" "Show accounts as hyperlinks" #f)
              options))))

    (test-assert "valid test currency"
      (and currency
           (string? (gnc-commodity-get-mnemonic currency))))

    ;; Test-harness commodity assignment can log GNC_IS_COMMODITY noise on stderr;
    ;; only assign when book/commodity-table is available and account lacks one.
    (when (and currency comm-table)
      (for-each
       (lambda (entry)
         (let ((acc (cdr entry)))
           (unless (gnc-account-is-root acc)
             (unless (xaccAccountGetCommodity acc)
               (xaccAccountSetCommodity acc currency)))))
       account-alist))

    ;; Populate deterministic transactions in 2026
    ;; 1. In-window, tag "proj:A" in memo (Fuel)
    (env-transfer env 10 01 2026 bank fuel 100
                  #:description "Service station"
                  #:memo "ref proj:A diesel")

    ;; 2. In-window, tag "proj:B" in description (Repairs)
    (env-transfer env 15 02 2026 bank repairs 250
                  #:description "Tractor proj:B parts"
                  #:memo "belt replacement")

    ;; 3. In-window, tag "proj:A" in notes (Income/Sales)
    (let ((tx (env-transfer env 20 03 2026 sales bank 1000
                            #:description "Invoice 101"
                            #:memo "payment")))
      (xaccTransSetNotes tx "customer note proj:A"))

    ;; 4. In-window, unmatched (Fuel)
    (env-transfer env 05 04 2026 bank fuel 50
                  #:description "Unmarked petrol"
                  #:memo "cash")

    ;; 5. In-window, closing transaction (Fuel) -- excluded by default
    (let ((tx (env-transfer env 30 06 2026 bank fuel 999
                            #:description "Closing entry"
                            #:memo "proj:A close")))
      (when (defined? 'xaccTransSetIsClosingTxn)
        (xaccTransSetIsClosingTxn tx #t)))

    ;; 6. Out-of-window transaction (2025) -- excluded from 2026 totals
    (env-transfer env 15 12 2025 bank fuel 777
                  #:description "Prior year proj:A"
                  #:memo "old")

    ;; 7. Deep child transaction (depth 3: Expenses -> DeepParent -> DeepChild)
    (env-transfer env 10 05 2026 bank deep-child 40
                  #:description "Deep expense"
                  #:memo "proj:B")

    (test-group "unfiltered-default"
      (let* ((options (default-options))
             (sxml (options->sxml options "unfiltered default"))
             (headers (sxml->table-row-col sxml 1 0 #f)))
        (test-equal "headers without filter"
          '("Account" "Total")
          (take headers (min 2 (length headers))))
        (test-equal "zero-balance account hidden by default"
          '()
          (sxml-find-text sxml 'td "ZeroExp"))
        (test-equal "full account path absent by default"
          '()
          (sxml-find-text sxml '(td a) "Expenses:"))
        (test-assert "depth-2 parent with non-zero descendant shown"
          (pair? (find-row-by-label sxml "DeepParent")))))

    (test-group "empty-accounts"
      (let* ((default-rows (length (sxml-table-rows
                                    (options->sxml (default-options) "empty baseline"))))
             (options (default-options))
             (_ (set-option! options "Accounts" "Select Accounts to Show" '()))
             (sxml (options->sxml options "empty accounts"))
             (empty-rows (length (sxml-table-rows sxml))))
        (test-assert "empty accounts renders table"
          (positive? empty-rows))
        (test-assert "empty accounts does not expand beyond default row count"
          (<= empty-rows default-rows))))

    (test-group "filter-text-with-unmatched"
      (let* ((options (default-options))
             (_ (set-option! options "General" "Filter Text" "proj:"))
             (_ (set-option! options "General" "Show unmatched" #t))
             (sxml (options->sxml options "filter with unmatched"))
             (headers (sxml->table-row-col sxml 1 0 #f)))
        (test-equal "headers with filter and unmatched"
          '("Account" "Proj:A" "Proj:B" "Unmatched" "Total")
          (take headers (min 5 (length headers))))
        ;; Fuel: 100 (proj:A) + 50 (unmatched) = 150; 2025 (777) & closing (999) excluded
        (let ((row (find-row-by-label sxml "Fuel")))
          (test-assert "fuel row exists" (pair? row))
          (test-equal "fuel row values (2025 777 & closing 999 excluded)"
            '("Fuel" "100.00" "" "50.00" "150.00")
            (map strip-commas row)))
        ;; Repairs: description tag proj:B = 250
        (let ((row (find-row-by-label sxml "Repairs")))
          (test-assert "repairs row exists" (pair? row))
          (test-equal "repairs row values (description tag)"
            '("Repairs" "" "250.00" "" "250.00")
            (map strip-commas row)))
        ;; Sales: notes tag proj:A = -1000 (income credit balance)
        (let ((row (find-row-by-label sxml "Sales")))
          (test-assert "sales row exists" (pair? row))
          (test-equal "sales row values (notes tag)"
            '("Sales" "-1000.00" "" "" "-1000.00")
            (map strip-commas row)))))

    (test-group "filter-text-without-unmatched"
      (let* ((options (default-options))
             (_ (set-option! options "General" "Filter Text" "proj:"))
             (_ (set-option! options "General" "Show unmatched" #f))
             (sxml (options->sxml options "filter without unmatched"))
             (headers (sxml->table-row-col sxml 1 0 #f))
             (fuel-row (find-row-by-label sxml "Fuel")))
        (test-equal "headers without unmatched"
          '("Account" "Proj:A" "Proj:B" "Total")
          (take headers (min 4 (length headers))))
        (test-assert "fuel row exists without unmatched column" (pair? fuel-row))
        (test-equal "fuel row omits unmatched 50.00"
          '("Fuel" "100.00" "" "100.00")
          (map strip-commas fuel-row))))

    (test-group "include-closing-transactions"
      (if (defined? 'xaccTransSetIsClosingTxn)
          (let* ((options (default-options))
                 (_ (set-option! options "General" "Filter Text" "proj:"))
                 (_ (set-option! options "General" "Show unmatched" #t))
                 (_ (set-option! options "General" "Exclude closing transactions" #f))
                 (sxml (options->sxml options "include closing"))
                 (row (find-row-by-label sxml "Fuel")))
            (test-assert "fuel row exists with closing txn" (pair? row))
            (test-equal "closing txn included in Proj:A for Fuel (100 + 999 = 1099)"
              '("Fuel" "1099.00" "" "50.00" "1149.00")
              (map strip-commas row)))
          (test-skip 1)))

    (test-group "show-zero-and-full-name"
      (let* ((options (default-options))
             (_ (set-option! options "General" "Show zero-balance accounts" #t))
             (_ (set-option! options "General" "Full Account Name" #t))
             (_ (set-option! options "General" "Show accounts as hyperlinks" #t))
             (sxml (options->sxml options "show zero and full name"))
             (zero-row (find-row-by-label sxml "ZeroExp"))
             (fuel-row (find-row-by-label sxml "Fuel")))
        (test-assert "zero-balance account row exists" (pair? zero-row))
        (test-equal "zero-balance account full name"
          (gnc-account-get-full-name zero-exp)
          (car zero-row))
        (test-assert "fuel row exists with full-name option enabled" (pair? fuel-row))
        (test-equal "full account name path rendered for Fuel"
          (gnc-account-get-full-name fuel)
          (car fuel-row))))

    (test-group "hyperlinks-enabled"
      (let* ((options (default-options))
             (_ (set-option! options "General" "Show accounts as hyperlinks" #t))
             (sxml (options->sxml options "hyperlinks enabled")))
        (test-assert "Fuel link rendered as anchor"
          (pair? (sxml-find-text sxml 'a "Fuel")))
        (test-assert "Repairs link rendered as anchor"
          (pair? (sxml-find-text sxml 'a "Repairs")))))

    (test-group "depth-limit"
      (let* ((options (default-options))
             (_ (set-option! options "Accounts" "Levels of Subaccounts" 2))
             (sxml (options->sxml options "depth limit 2")))
        (test-equal "depth-3 DeepChild hidden at level 2"
          '()
          (sxml-find-text sxml 'td "DeepChild"))))))
