;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; account-by-filter.scm -- Table of account balance grouped by filter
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

(define-module (gnucash reports standard account-by-filter))

(use-modules (gnucash engine)
             (gnucash utilities)
             (gnucash core-utils)
             (gnucash app-utils)
             (gnucash report)
             (gnucash html)
             (srfi srfi-1)
             (ice-9 regex))

(define reportname              (N_ "Account By Filter"))

;; Option definitions and account-type metadata.
(define optname-start-date      (N_ "Start Date"))
(define optname-end-date        (N_ "End Date"))
(define optname-full-acct-name  (N_ "Full Account Name"))
(define opthelp-full-acct-name  (N_ "Show full colon-separated account names."))
(define optname-show-zero-accts (N_ "Show zero-balance accounts"))
(define opthelp-show-zero-accts
  (N_ "Show zero-balance accounts; parent accounts with non-zero subaccount balances and top-level accounts with direct balances are always shown."))
(define optname-filter-text     (N_ "Filter Text"))
;; Note: filter matches a whitespace-delimited token.
(define opthelp-filter-text
  (N_ "Group transactions by the first token matching this prefix (memo, description, or notes)."))
(define optname-show-unmatched  (N_ "Show unmatched"))
(define opthelp-show-unmatched  (N_ "Show Unmatched column when Filter Text is set."))
(define optname-exclude-close   (N_ "Exclude closing transactions"))
(define opthelp-exclude-close   (N_ "Exclude transactions flagged as closing entries."))
(define optname-links           (N_ "Show accounts as hyperlinks"))
(define opthelp-links           (N_ "Link account names to their registers."))
(define optname-options-summary (N_ "Add options summary"))
(define opthelp-options-summary (N_ "Show options summary block."))

(define pagename-accounts       (N_ "Accounts"))
(define optname-accounts        (N_ "Select Accounts to Show"))
(define opthelp-accounts        (N_ "Report on these accounts."))
(define optname-depth-limit     (N_ "Levels of Subaccounts"))
(define opthelp-depth-limit     (N_ "Maximum account tree levels shown."))

;; Base set of account types supported by the report.
(define account-types
  (list ACCT-TYPE-BANK
        ACCT-TYPE-CASH
        ACCT-TYPE-CREDIT
        ACCT-TYPE-ASSET
        ACCT-TYPE-LIABILITY
        ACCT-TYPE-STOCK
        ACCT-TYPE-MUTUAL
        ACCT-TYPE-CURRENCY
        ACCT-TYPE-PAYABLE
        ACCT-TYPE-RECEIVABLE
        ACCT-TYPE-EQUITY
        ACCT-TYPE-INCOME
        ACCT-TYPE-EXPENSE
        ACCT-TYPE-TRADING))

;; Default selection for the account picker.
(define default-account-types
  (list ACCT-TYPE-INCOME
        ACCT-TYPE-EXPENSE))

;; Display order for sections in the rendered table:
;; Balance Sheet first, then P&L, then Trading.
(define section-types
  (list ACCT-TYPE-ASSET
        ACCT-TYPE-BANK
        ACCT-TYPE-CASH
        ACCT-TYPE-RECEIVABLE
        ACCT-TYPE-STOCK
        ACCT-TYPE-MUTUAL
        ACCT-TYPE-CURRENCY
        ACCT-TYPE-LIABILITY
        ACCT-TYPE-CREDIT
        ACCT-TYPE-PAYABLE
        ACCT-TYPE-EQUITY
        ACCT-TYPE-INCOME
        ACCT-TYPE-EXPENSE
        ACCT-TYPE-TRADING))

(define (account-type-label type-id)
  (cond
   ((eqv? type-id ACCT-TYPE-INCOME)     (G_ "Income"))
   ((eqv? type-id ACCT-TYPE-EXPENSE)    (G_ "Expense"))
   ((eqv? type-id ACCT-TYPE-ASSET)      (G_ "Asset"))
   ((eqv? type-id ACCT-TYPE-BANK)       (G_ "Bank"))
   ((eqv? type-id ACCT-TYPE-CASH)       (G_ "Cash"))
   ((eqv? type-id ACCT-TYPE-STOCK)      (G_ "Stock"))
   ((eqv? type-id ACCT-TYPE-MUTUAL)     (G_ "Mutual Fund"))
   ((eqv? type-id ACCT-TYPE-CURRENCY)   (G_ "Currency"))
   ((eqv? type-id ACCT-TYPE-RECEIVABLE) (G_ "Receivable"))
   ((eqv? type-id ACCT-TYPE-LIABILITY)  (G_ "Liability"))
   ((eqv? type-id ACCT-TYPE-CREDIT)     (G_ "Credit Card"))
   ((eqv? type-id ACCT-TYPE-PAYABLE)    (G_ "Payable"))
   ((eqv? type-id ACCT-TYPE-EQUITY)     (G_ "Equity"))
   ((eqv? type-id ACCT-TYPE-TRADING)    (G_ "Trading"))
   (else (G_ "Other"))))

;; Report options database builder.
(define (options-generator)
  (let* ((options (gnc-new-optiondb))
         (all-descendants
          (gnc-account-get-descendants-sorted (gnc-get-current-root-account)))
         (selectable-accounts
          (gnc:filter-accountlist-type account-types all-descendants))
         (default-accounts
          (gnc:filter-accountlist-type default-account-types selectable-accounts)))

    (gnc:options-add-date-interval!
     options gnc:pagename-general
     optname-start-date optname-end-date "a")

    (gnc-register-account-list-option options
      pagename-accounts optname-accounts
      "b" opthelp-accounts default-accounts)

    (gnc:options-add-account-levels!
     options pagename-accounts optname-depth-limit
     "c" opthelp-depth-limit 3)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-full-acct-name
      "d" opthelp-full-acct-name #f)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-show-zero-accts
      "e" opthelp-show-zero-accts #f)

    (gnc-register-string-option options
      gnc:pagename-general optname-filter-text
      "f" opthelp-filter-text "")

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-show-unmatched
      "g" opthelp-show-unmatched #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-exclude-close
      "h" opthelp-exclude-close #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-links
      "i" opthelp-links #t)

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

;; Account hierarchy and visibility filtering.
(define (account-same? a b)
  (or (eq? a b) (equal? a b)))

(define (account-member? acc acc-list)
  (any (lambda (a) (account-same? a acc)) acc-list))

(define (account-assoc acc alist)
  (find (lambda (entry) (account-same? (car entry) acc)) alist))

(define (account-delete-duplicates acc-list)
  (let loop ((rest acc-list) (seen '()))
    (if (null? rest)
        (reverse seen)
        (let ((acc (car rest)))
          (if (account-member? acc seen)
              (loop (cdr rest) seen)
              (loop (cdr rest) (cons acc seen)))))))

(define (account-depth account)
  (let loop ((acc account) (d 0))
    (if (or (not acc) (gnc-account-is-root acc))
        d
        (loop (gnc-account-get-parent acc) (1+ d)))))

(define (within-depth-limit? account depth-limit)
  (or (not (number? depth-limit))
      (<= (account-depth account) depth-limit)))

(define (ancestors-for-account account depth-limit)
  (let loop ((acc (gnc-account-get-parent account)) (acc-list '()))
    (if (or (not acc) (gnc-account-is-root acc))
        acc-list
        (loop (gnc-account-get-parent acc)
              (if (within-depth-limit? acc depth-limit)
                  (cons acc acc-list)
                  acc-list)))))

(define (zero-scan-data account)
  `((commodity . ,(xaccAccountGetCommodity account))
    (total . ,(gnc-numeric-zero))
    (unmatched . ,(gnc-numeric-zero))
    (matched . ())))

(define (account-nonzero-flag scanned-nonzero-alist acc)
  (let ((entry (account-assoc acc scanned-nonzero-alist)))
    (and entry (cdr entry))))

(define (section-items-with-ancestors sorted-all type-id selected-scanned depth-limit nonzero-alist)
  (let* ((type-selected
          (filter (lambda (item)
                    (eqv? (xaccAccountGetType (car item)) type-id))
                  selected-scanned))
         (nonzero-accs
          (filter-map
           (lambda (item)
             (let ((acc (car item)))
               (and (account-nonzero-flag nonzero-alist acc)
                    acc)))
           type-selected))
         (needed-ancestors
          (account-delete-duplicates
           (append-map
            (lambda (acc) (ancestors-for-account acc depth-limit))
            nonzero-accs)))
         (allowed-accs
          (account-delete-duplicates
           (append (map car type-selected) needed-ancestors))))
    (filter-map
     (lambda (acc)
       (and (eqv? (xaccAccountGetType acc) type-id)
            (account-member? acc allowed-accs)
            (let ((existing (account-assoc acc type-selected)))
              (or existing (cons acc (zero-scan-data acc))))))
     sorted-all)))

(define (has-nonzero-descendant-in-items? parent sec-items item-nonzero?)
  (any (lambda (item)
         (and (item-nonzero? item)
              (let loop ((cur (gnc-account-get-parent (car item))))
                (and cur
                     (not (gnc-account-is-root cur))
                     (or (account-same? cur parent)
                         (loop (gnc-account-get-parent cur)))))))
       sec-items))

(define (section-visible-accounts sec-items selected-accs depth-limit show-zero-accts? displayed-vals-fn)
  (let* ((item-nonzero?
          (lambda (item)
            (any (lambda (v) (not (gnc-numeric-zero-p v)))
                 (displayed-vals-fn item)))))
    (filter-map
     (lambda (item)
       (let* ((acc (car item))
              (depth (account-depth acc)))
         (and (within-depth-limit? acc depth-limit)
              (if (= depth 1)
                  ;; Top-level accounts (Income, Expenses) only show if they have a direct non-zero amount
                  (item-nonzero? item)
                  ;; All other parents show if non-zero, if any descendant is non-zero,
                  ;; or if selected with show-zero-accts? enabled
                  (or (item-nonzero? item)
                      (has-nonzero-descendant-in-items? acc sec-items item-nonzero?)
                      (and show-zero-accts?
                           (account-member? acc selected-accs))))
              acc)))
     sec-items)))

;; Split scanning, regex classification, and currency-keyed totals.
(define (classify-split split prefix-regex)
  (let* ((trans (xaccSplitGetParent split))
         (memo  (or (xaccSplitGetMemo split) ""))
         (desc  (or (xaccTransGetDescription trans) ""))
         (notes (or (xaccTransGetNotes trans) ""))
         (haystack (string-downcase (string-append memo " " desc " " notes)))
         (m (and prefix-regex (regexp-exec prefix-regex haystack))))
    (if m
        (string-titlecase (match:substring m 2))
        'unmatched)))

(define (split-in-window? split start-date end-date exclude-close?)
  (let* ((trans (xaccSplitGetParent split))
         (tx-date (xaccTransGetDate trans))
         (is-closing? (and (defined? 'xaccTransGetIsClosingTxn)
                           (xaccTransGetIsClosingTxn trans))))
    (and (>= tx-date start-date)
         (<= tx-date end-date)
         (not (and exclude-close? is-closing?)))))

(define (numeric-add a b)
  (gnc-numeric-add a b GNC-DENOM-AUTO GNC-HOW-RND-ROUND))

(define (comm-key comm)
  (if comm
      (string-append (or (gnc-commodity-get-namespace comm) "")
                     ":"
                     (or (gnc-commodity-get-mnemonic comm) ""))
      "NONE"))

(define (comm-alist-add alist comm val)
  (if (gnc-numeric-zero-p val)
      alist
      (let* ((key (comm-key comm))
             (entry (find (lambda (p) (string=? (comm-key (car p)) key)) alist)))
        (if entry
            (map (lambda (p)
                   (if (string=? (comm-key (car p)) key)
                       (cons (car p) (numeric-add (cdr p) val))
                       p))
                 alist)
            (cons (cons comm val) alist)))))

(define (comm-alist-merge a b)
  (fold (lambda (entry acc) (comm-alist-add acc (car entry) (cdr entry)))
        a b))

(define (scan-account-splits account start-date end-date exclude-close?
                             has-filter? prefix-regex)
  (let ((acc-comm (xaccAccountGetCommodity account)))
    (let loop ((splits (xaccAccountGetSplitList account))
               (total (gnc-numeric-zero))
               (unmatched (gnc-numeric-zero))
               (matched-alist '()))
      (if (null? splits)
          `((commodity . ,acc-comm)
            (total . ,total)
            (unmatched . ,unmatched)
            (matched . ,matched-alist))
          (let ((split (car splits))
                (rest  (cdr splits)))
            (if (not (split-in-window? split start-date end-date exclude-close?))
                (loop rest total unmatched matched-alist)
                (let* ((val (xaccSplitGetValue split))
                       (new-total (numeric-add total val)))
                  (if (not has-filter?)
                      (loop rest new-total unmatched matched-alist)
                      (let ((bucket (classify-split split prefix-regex)))
                        (if (eq? bucket 'unmatched)
                            (loop rest new-total (numeric-add unmatched val) matched-alist)
                            (let* ((entry (assoc bucket matched-alist))
                                   (prev (if entry (cdr entry) (gnc-numeric-zero)))
                                   (updated-val (numeric-add prev val))
                                   (new-matched
                                    (if entry
                                        (map (lambda (pair)
                                               (if (equal? (car pair) bucket)
                                                   (cons bucket updated-val)
                                                   pair))
                                             matched-alist)
                                        (cons (cons bucket updated-val) matched-alist))))
                              (loop rest new-total unmatched new-matched))))))))))))

(define (sum-column-by-commodity items col-key)
  (fold
   (lambda (item acc-alist)
     (let* ((data (cdr item))
            (comm (assq-ref data 'commodity))
            (val (cond
                  ((eq? col-key 'total) (assq-ref data 'total))
                  ((eq? col-key 'unmatched) (assq-ref data 'unmatched))
                  (else
                   (let ((entry (assoc col-key (assq-ref data 'matched))))
                     (if entry (cdr entry) (gnc-numeric-zero)))))))
       (comm-alist-add acc-alist comm val)))
   '()
   items))

;; Assemble visible row values and append a folded Total column when enabled.
(define (finalise-row-vals matched-vals unmatched total
                           has-filter? include-unmatched? add-total-col?)
  (let ((base-vals
         (if (not has-filter?)
             (list total)
             (append
              matched-vals
              (if include-unmatched? (list unmatched) '())))))
    (if add-total-col?
        (append base-vals
                (list (fold numeric-add (gnc-numeric-zero) base-vals)))
        base-vals)))

;; Assemble currency-keyed total cells and append a merged Total cell when enabled.
(define (finalise-total-cells matched-alists unmatched-alist total-alist
                              has-filter? include-unmatched? add-total-col?)
  (let ((base-cells
         (if (not has-filter?)
             (list total-alist)
             (append
              matched-alists
              (if include-unmatched? (list unmatched-alist) '())))))
    (if add-total-col?
        (append base-cells
                (list (fold comm-alist-merge '() base-cells)))
        base-cells)))

;; HTML cell builders and main report renderer.
(define (make-account-label-cell account full-acct-name? links?)
  (let* ((depth (account-depth account))
         (indent-spaces
          (if full-acct-name?
              ""
              (string-concatenate (make-list (max 0 (* (1- depth) 2)) "&nbsp;&nbsp;"))))
         (base-name
          (if full-acct-name?
              (gnc-account-get-full-name account)
              (xaccAccountGetName account)))
         (display-html
          (if links?
              (gnc:make-html-text
               indent-spaces
               (gnc:html-markup-anchor (gnc:account-anchor-text account) base-name))
              (string-append indent-spaces base-name))))
    (gnc:make-html-table-cell/markup "text-cell" display-html)))

(define (format-plain-amount val commodity)
  (if commodity
      (xaccPrintAmount val (gnc-commodity-print-info commodity #f))
      (number->string (gnc-numeric-to-double val))))

(define (make-amount-cell val commodity style-class)
  (let* ((is-zero?
          (cond
           ((not val) #t)
           ((number? val) (zero? val))
           ((pair? val) (gnc-numeric-zero-p val))
           (else #f))))
    (gnc:make-html-table-cell/markup
     style-class
     (if is-zero?
         ""
         (format-plain-amount val commodity)))))

(define (make-currency-totals-cell comm-alist style-class . rest)
  (let* ((force-mnemonic? (and (pair? rest) (car rest)))
         (sorted (sort comm-alist
                       (lambda (a b)
                         (string<? (comm-key (car a)) (comm-key (car b))))))
         (entries
          (filter-map
           (lambda (entry)
             (let ((comm (car entry))
                   (val  (cdr entry)))
               (and (not (gnc-numeric-zero-p val))
                    (cons comm val))))
           sorted))
         (show-mnemonic? (or force-mnemonic? (> (length entries) 1)))
         (lines
          (map (lambda (entry)
                 (let ((comm (car entry))
                       (val  (cdr entry)))
                   (string-append
                    (format-plain-amount val comm)
                    (if (and show-mnemonic? comm)
                        (string-append " " (gnc-commodity-get-mnemonic comm))
                        ""))))
               entries)))
    (gnc:make-html-table-cell/markup
     style-class
     (if (null? lines)
         ""
         (string-join lines "<br>")))))

(define (document-renderer report-obj)
  (let* ((opts (gnc:report-options report-obj))
         (get-val (lambda (section name)
                    (gnc-optiondb-lookup-value opts section name)))
         (start-date (gnc:time64-start-day-time
                      (gnc:date-option-absolute-time
                       (get-val gnc:pagename-general optname-start-date))))
         (end-date (gnc:time64-end-day-time
                    (gnc:date-option-absolute-time
                     (get-val gnc:pagename-general optname-end-date))))
         (raw-accounts (or (get-val pagename-accounts optname-accounts) '()))
         (sorted-all (gnc-account-get-descendants-sorted (gnc-get-current-root-account)))
         (accounts
          (filter (lambda (acc) (account-member? acc raw-accounts)) sorted-all))
         (depth-limit (get-val pagename-accounts optname-depth-limit))
         (full-acct-name? (get-val gnc:pagename-general optname-full-acct-name))
         (show-zero-accts? (get-val gnc:pagename-general optname-show-zero-accts))
         (raw-filter (or (get-val gnc:pagename-general optname-filter-text) ""))
         (filter-text (string-trim-both raw-filter))
         (has-filter? (not (string=? filter-text "")))
         (prefix-regex
          (and has-filter?
               (make-regexp
                (string-append "(^|[[:space:]])("
                               (regexp-quote (string-downcase filter-text))
                               "[^[:space:]]*)"))))
         (show-unmatched?
          (let ((v (get-val gnc:pagename-general optname-show-unmatched)))
            (if (boolean? v) v #t)))
         (include-unmatched? (and has-filter? show-unmatched?))
         (exclude-close? (get-val gnc:pagename-general optname-exclude-close))
         (links? (get-val gnc:pagename-general optname-links))
         (show-summary?
          (not (eq? 'never
                    (get-val gnc:pagename-general optname-options-summary))))
         (doc (gnc:make-html-document)))

    (gnc:html-document-set-title! doc (G_ reportname))

    (if (null? accounts)
        (gnc:html-document-add-object!
         doc (gnc:html-make-no-account-warning
              (G_ reportname) (gnc:report-id report-obj)))
        (let* ((scanned
                (map (lambda (acc)
                       (cons acc
                             (scan-account-splits
                              acc start-date end-date exclude-close?
                              has-filter? prefix-regex)))
                     accounts))
               (report-commodities
                (delete-duplicates
                 (append-map
                  (lambda (item)
                    (let* ((data (cdr item))
                           (comm (assq-ref data 'commodity))
                           (vals (cons (assq-ref data 'total)
                                       (cons (assq-ref data 'unmatched)
                                             (map cdr (assq-ref data 'matched))))))
                      (if (any (lambda (v) (not (gnc-numeric-zero-p v))) vals)
                          (list (comm-key comm))
                          '())))
                  scanned)
                 string=?))
               (report-mixed-currency? (> (length report-commodities) 1))
               (matched-columns
                (if (not has-filter?)
                    '()
                    (sort
                     (delete-duplicates
                      (append-map
                       (lambda (item)
                         (map car (assq-ref (cdr item) 'matched)))
                       scanned)
                      string=?)
                     string<?)))
               (base-cols
                (if (not has-filter?)
                    (list (G_ "Total"))
                    (append
                     matched-columns
                     (if include-unmatched? (list (G_ "Unmatched")) '()))))
               (add-total-col? (> (length base-cols) 1))
               (extra-cols
                (if add-total-col?
                    (append base-cols (list (G_ "Total")))
                    base-cols))
               (item-displayed-vals
                (lambda (item)
                  (let* ((data (cdr item))
                         (m-alist (assq-ref data 'matched))
                         (matched-vals
                          (map (lambda (col)
                                 (let ((entry (assoc col m-alist)))
                                   (if entry (cdr entry) (gnc-numeric-zero))))
                               matched-columns)))
                    (finalise-row-vals matched-vals
                                       (assq-ref data 'unmatched)
                                       (assq-ref data 'total)
                                       has-filter?
                                       include-unmatched?
                                       add-total-col?))))
               (scanned-nonzero-alist
                (map (lambda (item)
                       (cons (car item)
                             (any (lambda (v) (not (gnc-numeric-zero-p v)))
                                  (item-displayed-vals item))))
                     scanned))
               (table (gnc:make-html-table)))

          (gnc:html-document-add-object!
           doc (gnc:make-html-text
                (gnc:html-markup-p
                 (if (and has-filter? (not show-summary?))
                     (format #f "~a: ~a to ~a — ~a: ~s"
                             (G_ "Period")
                             (qof-print-date start-date)
                             (qof-print-date end-date)
                             (G_ "Filter Text")
                             filter-text)
                     (format #f "~a: ~a to ~a"
                             (G_ "Period")
                             (qof-print-date start-date)
                             (qof-print-date end-date))))))

          (gnc:html-table-set-col-headers!
           table
           (append (list (G_ "Account")) extra-cols))

          (for-each
           (lambda (type-id)
             (let ((sec-items
                    (section-items-with-ancestors
                     sorted-all type-id scanned depth-limit scanned-nonzero-alist)))
               (unless (null? sec-items)
                 (let ((visible-accs
                        (section-visible-accounts
                         sec-items accounts depth-limit show-zero-accts? item-displayed-vals)))
                   (unless (null? visible-accs)
                     (gnc:html-table-append-row/markup!
                      table
                      "primary-subheading"
                      (cons
                       (gnc:make-html-table-header-cell/markup
                        "column-heading-left" (account-type-label type-id))
                       (make-list (length extra-cols)
                                  (gnc:make-html-table-cell/markup "text-cell" ""))))

                     (for-each
                      (lambda (acc)
                        (let* ((item (account-assoc acc sec-items))
                               (acc-comm (assq-ref (cdr item) 'commodity))
                               (displayed-vals (item-displayed-vals item)))
                          (gnc:html-table-append-row!
                           table
                           (cons
                            (make-account-label-cell acc full-acct-name? links?)
                            (map (lambda (v)
                                   (make-amount-cell v acc-comm "number-cell"))
                                 displayed-vals)))))
                      visible-accs)

                     ;; Section subtotal row
                     (let* ((matched-sec-alists
                             (if (not has-filter?)
                                 '()
                                 (map (lambda (col) (sum-column-by-commodity sec-items col))
                                      matched-columns)))
                            (sec-cells
                             (finalise-total-cells matched-sec-alists
                                                   (sum-column-by-commodity sec-items 'unmatched)
                                                   (sum-column-by-commodity sec-items 'total)
                                                   has-filter?
                                                   include-unmatched?
                                                   add-total-col?)))
                       (gnc:html-table-append-row!
                        table
                        (cons
                         (gnc:make-html-table-cell/markup
                          "total-label-cell"
                          (format #f "~a ~a" (G_ "Total") (account-type-label type-id)))
                         (map (lambda (alist)
                                (make-currency-totals-cell
                                 alist "total-number-cell" report-mixed-currency?))
                              sec-cells)))))))))
           section-types)

          ;; Final Filtered Total row across all selected accounts
          (let* ((matched-grand-alists
                  (if (not has-filter?)
                      '()
                      (map (lambda (col) (sum-column-by-commodity scanned col))
                           matched-columns)))
                 (grand-cells
                  (finalise-total-cells matched-grand-alists
                                        (sum-column-by-commodity scanned 'unmatched)
                                        (sum-column-by-commodity scanned 'total)
                                        has-filter?
                                        include-unmatched?
                                        add-total-col?)))
            (gnc:html-table-append-row/markup!
             table
             "grand-total"
             (cons
              (gnc:make-html-table-cell/markup
               "total-label-cell" (G_ "Filtered Total"))
              (map (lambda (alist)
                     (make-currency-totals-cell
                      alist "total-number-cell" report-mixed-currency?))
                   grand-cells))))

          (gnc:html-document-add-object! doc table)))

    doc))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid "7c4e9b2a3f1d4a8e9c6b5d2e7f0a1b3c"
 'menu-path (list gnc:menuname-multicolumn)
 'options-generator options-generator
 'renderer document-renderer)
 