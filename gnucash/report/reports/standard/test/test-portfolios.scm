(use-modules (gnucash engine))
(use-modules (gnucash app-utils))
(use-modules (gnucash utilities))
(use-modules (tests test-engine-extras))
(use-modules (gnucash reports standard portfolio))
(use-modules (gnucash reports standard advanced-portfolio))
(use-modules (gnucash report stylesheets plain))
(use-modules (gnucash report))
(use-modules (tests test-report-extras))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-9))
(use-modules (srfi srfi-26))
(use-modules (srfi srfi-64))
(use-modules (tests srfi64-extras))
(use-modules (ice-9 match))
(use-modules (ice-9 format))
(use-modules (sxml simple))
(use-modules ((sxml xpath) #:select (sxpath)))

;; This is implementation testing for both the Portfolio and the
;; Advanced Portfolio Report.
;;
;; Layout:
;;  1. basis methods over a long transaction history
;;  2. salient option combinations against an independent model of a
;;     small hand-built book
;;  3. accounting scenarios (DRP, stock splits, spin-offs, ...) across
;;     every basis-method x brokerage-fee combination

(define portfolio-uuid "4a6b82e8678c4f3d9e85d9f09634ca89")
(define advanced-uuid "21d7cfc59fc74f22887596ebde7e462d")

;; Explicitly set locale to make the report output predictable
(setlocale LC_ALL "C")

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-portfolios.scm")
  (advanced-tests)
  (portfolio-matrix-tests)
  (portfolio-misc-tests)
  (portfolio-gain-split-tests)
  (advanced-matrix-tests)
  (advanced-misc-tests)
  (advanced-scenario-tests)
  (no-account-tests)
  (test-end "test-portfolios.scm"))

(define (options->sxml uuid options test-title)
  (gnc:options->sxml uuid options "test-apr" test-title))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

;; regression over one long history: several lots, successive stock
;; splits, sales against them and a spin-off
(define (advanced-tests)
  (test-group-with-cleanup "advanced-portfolio-tests"
;; let* required here to ensure that the book is created before creating the options.
    (let* ((account-alist (create-stock-test-data))
           (options (gnc:make-report-options advanced-uuid)))
      (let ((sxml (options->sxml advanced-uuid options "basic average")))
        (test-equal "advanced: average basis"
          '("AAPL" "AAPL" "NASDAQ" "42.00" "$6.00" "$484.88" "$252.00" "$800.00"
            "$543.00" "$227.88" "-$232.88" "-$5.00" "-0.63%" "$4.00"
            "$10.00" "-$1.00" "-0.13%")
          (sxml->table-row-col sxml 1 1 #f)))

      (set-option! options "General" "Basis calculation method" 'fifo-basis)
      (let ((sxml (options->sxml advanced-uuid options "basic fifo")))
        (test-equal "advanced: fifo basis"
          '("AAPL" "AAPL" "NASDAQ" "42.00" "$6.00" "$543.94" "$252.00" "$800.00"
            "$543.00" "$286.94" "-$291.94" "-$5.00" "-0.63%" "$4.00" "$10.00"
            "-$1.00" "-0.13%")
          (sxml->table-row-col sxml 1 1 #f)))

      (set-option! options "General" "Basis calculation method" 'filo-basis)
      (let ((sxml (options->sxml advanced-uuid options "basic filo")))
        (test-equal "advanced: filo basis"
          '("AAPL" "AAPL" "NASDAQ" "42.00" "$6.00" "$400.00" "$252.00" "$800.00"
            "$543.00" "$143.00" "-$148.00" "-$5.00" "-0.63%" "$4.00" "$10.00"
            "-$1.00" "-0.13%")
          (sxml->table-row-col sxml 1 1 #f))))
    (teardown)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; helpers

(define (dmy d m y) (gnc-dmy2time64 d m y))

(define (option-value options section name)
  (gnc-optiondb-lookup-value (gnc:optiondb options) section name))

;; settings: list of (section name value)
(define (apply-settings! options settings)
  (for-each (match-lambda
              ((section name value) (set-option! options section name value)))
            settings))

;; render in memory; returns (values document sxml)
(define (render-report uuid settings)
  (let ((options (gnc:make-report-options uuid)))
    (apply-settings! options settings)
    (let* ((template (gnc:find-report-template uuid))
           (report (gnc-report-find (gnc:make-report uuid options)))
           (document ((gnc:report-template-renderer template) report)))
      (gnc:html-document-set-style-sheet! document (gnc:report-stylesheet report))
      (values document
              (xml->sxml (gnc:html-document-render document)
                         #:trim-whitespace? #t
                         #:entities '((nbsp . "\xa0") (ndash . "­")))))))

(define (render-sxml uuid settings)
  (call-with-values (lambda () (render-report uuid settings))
    (lambda (document sxml) sxml)))

(define (node-text node)
  (string-trim-both (string-concatenate ((sxpath '(// *text*)) node))))

;; every row of the report table as a list of strings, ONE PER CELL, so
;; that blank cells keep their column position
(define (table-rows sxml)
  (match ((sxpath '(// (table 1))) sxml)
    ((table . _)
     (filter-map (lambda (tr)
                   (let ((cells (filter (match-lambda
                                          (((or 'th 'td) . _) #t)
                                          (_ #f))
                                        (cdr tr))))
                     (and (pair? cells) (map node-text cells))))
                 ((sxpath '(// tr)) table)))
    (() '())))

(define (header-row sxml) (car (table-rows sxml)))

;; data rows: those between the header and the grand-total <hr> row
(define (data-rows sxml)
  (take-while (lambda (row) (not (equal? row '(""))))
              (cdr (table-rows sxml))))

(define (total-row sxml) (last (table-rows sxml)))

(define (row-for sxml name)
  (find (lambda (row) (string=? (car row) name)) (data-rows sxml)))

(define (page-text sxml) (node-text sxml))

(define (money commodity amount)
  (gnc:monetary->string
   (gnc:make-gnc-monetary
    commodity
    (gnc-numeric-convert amount (gnc-commodity-get-fraction commodity)
                         GNC-RND-ROUND))))

(define (percent part whole)
  (if (zero? whole)
      ""
      (format #f "~,2f%" (* 100 (/ (exact->inexact part) (exact->inexact whole))))))

(define (cartesian . lists)
  (fold-right (lambda (choices acc)
                (append-map (lambda (c) (map (cut cons c <>) acc)) choices))
              '(())
              lists))

;; run (check combo) over all combos; check returns #f when good, or a
;; description of the mismatch. One assertion per group keeps the log
;; readable; the first few failing combinations are printed.
(define (test-combos name combos check)
  (let ((failures (filter-map
                   (lambda (combo)
                     (let ((result (check combo)))
                       (and result (cons combo result))))
                   combos)))
    (test-equal (format #f "~a (~a combinations)" name (length combos))
      '()
      (take failures (min 3 (length failures))))))

(define (mismatch label expected actual)
  (and (not (equal? expected actual))
       (list label 'expected expected 'actual actual)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; the matrix book
;;
;;  Broker:ACME  (NYSE)
;;    10 Jan 2000  buy  100 @ $10, fee $10
;;    10 Mar 2000  buy  100 @ $20, fee $20
;;    10 Jun 2000  sell 150 @ $30, fee $30
;;    10 Sep 2000  cash dividend $50
;;  Broker:BETA  (NASDAQ)
;;    15 Feb 2000  buy 10 @ $5, no fee, never in the price db
;;  Broker:EMPTY   no transactions at all
;;  Broker:GONE    buy 10 @ $10 (1 Feb), sell all @ $15 (1 May)
;;  Bank -> AUD Bank  US$100 = A$150 (2 Jan 2000)
;;
;;  ACME prices (US$): 1 Feb 2000 12, 1 Jul 2000 32, 1 Jan 2001 40
;;  US$1 = A$1.50

(define-record-type <book>
  (make-book usd aud accounts)
  book?
  (usd book-usd)
  (aud book-aud)
  (accounts book-accounts))

(define (book-account bk name) (assoc-ref (book-accounts bk) name))

(define (new-stock book mnemonic namespace fraction)
  (gnc-commodity-table-insert
   (gnc-commodity-table-get-table book)
   (gnc-commodity-new book mnemonic namespace mnemonic "" fraction)))

(define (currency mnemonic)
  (gnc-commodity-table-lookup
   (gnc-commodity-table-get-table (gnc-get-current-book))
   "CURRENCY" mnemonic))

(define (stock-structure names)
  (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
        (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
        (list "AUD Bank" (list (cons 'type ACCT-TYPE-BANK)))
        (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
        (list "Fees" (list (cons 'type ACCT-TYPE-EXPENSE)))
        (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))
        (cons* "Broker" (list (cons 'type ACCT-TYPE-ASSET))
               (map (lambda (n) (list n (list (cons 'type ACCT-TYPE-STOCK))))
                    names))))

;; returns (values env accounts-alist)
(define (make-accounts names)
  (let* ((book (gnc-get-current-book))  ; must exist before the accounts
         (env (create-test-env))
         (accounts (env-create-account-structure-alist env (stock-structure names))))
    (xaccAccountSetCommodity (assoc-ref accounts "AUD Bank") (currency "AUD"))
    (for-each (lambda (n)
                (xaccAccountSetCommodity (assoc-ref accounts n)
                                         (new-stock book n "NYSE" 1000000)))
              names)
    (values env accounts)))

;; splits: list of (account-name value amount)
(define* (post env accounts d m y splits #:key currency)
  (env-create-multisplit-transaction
   env d m y
   (map (match-lambda
          ((name value amount) (vector (assoc-ref accounts name) value amount)))
        splits)
   #:pricedb? #f
   #:currency (or currency (gnc-default-currency))))

(define (add-price commodity-account accounts d m y price)
  (gnc-pricedb-create
   (gnc-default-currency)
   (xaccAccountGetCommodity (assoc-ref accounts commodity-account))
   (dmy d m y) price))

(define (create-matrix-book)
  (call-with-values
      (lambda () (make-accounts '("ACME" "BETA" "EMPTY" "GONE")))
    (lambda (env a)
      (let ((usd (gnc-default-currency))
            (aud (currency "AUD"))
            (beta (assoc-ref a "BETA")))
        (xaccAccountSetCommodity
         beta (new-stock (gnc-get-current-book) "BTA" "NASDAQ" 1000000))
        (post env a 2 1 2000 '(("Bank" -100 -100) ("AUD Bank" 100 150)))
        (post env a 10 1 2000 '(("ACME" 1000 100) ("Fees" 10 10) ("Bank" -1010 -1010)))
        (post env a 10 3 2000 '(("ACME" 2000 100) ("Fees" 20 20) ("Bank" -2020 -2020)))
        (post env a 10 6 2000 '(("ACME" -4500 -150) ("Fees" 30 30) ("Bank" 4470 4470)))
        (post env a 10 9 2000 '(("ACME" 0 0) ("Income" -50 -50) ("Bank" 50 50)))
        (post env a 15 2 2000 '(("BETA" 50 10) ("Bank" -50 -50)))
        (post env a 1 2 2000 '(("GONE" 100 10) ("Bank" -100 -100)))
        (post env a 1 5 2000 '(("GONE" -150 -10) ("Bank" 150 150)))
        (add-price "ACME" a 1 2 2000 12)
        (add-price "ACME" a 1 7 2000 32)
        (add-price "ACME" a 1 1 2001 40)
        (gnc-pricedb-create aud usd (dmy 2 1 2000) 3/2)
        (make-book usd aud a)))))

;; report dates used by the matrices
(define dates
  `((before-any . ,(dmy 31 12 1999))
    (two-buys   . ,(dmy 1 4 2000))
    (after-sale . ,(dmy 1 8 2000))
    (dividend   . ,(dmy 15 12 2000))))

(define (date-setting key)
  (list "General" "Date" (cons 'absolute (assq-ref dates key))))

(define portfolio-sources
  '(average-cost weighted-average pricedb-before pricedb-nearest pricedb-latest))
(define advanced-sources '(pricedb-latest pricedb-nearest))
(define basis-methods '(average-basis fifo-basis filo-basis))
(define fee-methods '(include-in-basis include-in-gain ignore-brokerage))
(define booleans '(#t #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; portfolio.scm: price-source x date x currency x include-empty x accounts

;; expected US$ price of ACME; #f means no price is available
(define (portfolio-acme-price source date)
  (case source
    ((pricedb-latest) 40)
    ((pricedb-nearest) (case date ((before-any two-buys) 12) ((after-sale) 32) (else 40)))
    ((pricedb-before) (case date ((before-any) #f) ((two-buys) 12) (else 32)))
    ;; both trade-derived sources: nothing traded yet -> 0
    ((weighted-average)
     ;; sum of |value| over sum of |shares|
     (case date ((before-any) 0) ((two-buys) 15) (else 150/7)))
    ((average-cost)
     ;; NET value over NET shares: after the sale this is
     ;; (3000 - 4500) / (200 - 150) = -30, reported as 30
     (case date ((before-any) 0) ((two-buys) 15) (else 30)))))

(define (acme-shares date)
  (case date ((before-any) 0) ((two-buys) 200) (else 50)))

(define (gone-shares date)
  (case date ((two-buys) 10) (else 0)))

(define (portfolio-matrix-tests)
  (test-group-with-cleanup "portfolio-matrix"
    (let* ((bk (create-matrix-book))
           (usd (book-usd bk))
           (aud (book-aud bk)))
      (let ((check
             (match-lambda
               ((source date cur include-empty)
                (let* ((report-currency (if (eq? cur 'usd) usd aud))
                       (rate (if (eq? cur 'usd) 1 3/2))
                       (sxml (render-sxml
                              portfolio-uuid
                              `(("General" "Price Source" ,source)
                                ,(date-setting date)
                                ("General" "Report's currency" ,report-currency)
                                ("Accounts" "Include accounts with no shares" ,include-empty)
                                ("Accounts" "Accounts"
                                 ,(map (cut book-account bk <>) '("ACME" "EMPTY"))))))
                       (value (money report-currency
                                     (* (acme-shares date)
                                        (or (portfolio-acme-price source date) 0)
                                        rate)))
                       (acme (row-for sxml "ACME")))
                  (or (mismatch 'accounts
                                (append (if (or include-empty (positive? (acme-shares date)))
                                            '("ACME") '())
                                        (if include-empty '("EMPTY") '()))
                                (map car (data-rows sxml)))
                      (and acme (mismatch 'value value (sixth acme)))
                      ;; nothing is totalled before the first included account
                      (mismatch 'total
                                (if (or acme include-empty)
                                    (list "Total" (if acme value (money report-currency 0)))
                                    '(""))
                                (total-row sxml))))))))
        (test-combos "portfolio: price source x report date"
                     (cartesian portfolio-sources (map car dates) '(usd) '(#f))
                     check)
        (test-combos "portfolio: price source x foreign currency"
                     (cartesian portfolio-sources '(after-sale) '(aud) '(#f))
                     check)
        (test-combos "portfolio: include accounts with no shares"
                     (cartesian '(pricedb-latest) '(before-any dividend) '(usd) booleans)
                     check))

      ;; the price column
      (for-each
       (match-lambda
         ((source date expected)
          (let ((row (row-for (render-sxml portfolio-uuid
                                           `(("General" "Price Source" ,source)
                                             ,(date-setting date)))
                              "ACME")))
            (test-equal (format #f "portfolio price column ~a ~a" source date)
              expected (fifth row)))))
       `((pricedb-latest   two-buys   "$40.00")
         (pricedb-nearest  two-buys   "$12.00")
         (pricedb-nearest  after-sale "$32.00")
         (pricedb-nearest  dividend   "$40.00")
         (pricedb-before   dividend   "$32.00")
         (average-cost     two-buys   "$15.00")
         (average-cost     after-sale "$30.00")
         (weighted-average two-buys   "$15.00")
         (weighted-average after-sale "$21.43"))))
    (teardown)))

(define fraction-digits
  ;; 1234.567891 shares shown with 0..9 decimal places
  ;; NB: zero places currently leaves a trailing decimal point
  '("1,235." "1,234.6" "1,234.57" "1,234.568" "1,234.5679" "1,234.56789"
    "1,234.567891" "1,234.5678910" "1,234.56789100" "1,234.567891000"))

(define (create-fraction-book)
  (call-with-values (lambda () (make-accounts '("FRAC")))
    (lambda (env a)
      (post env a 1 1 2000 '(("FRAC" 1234567891/1000000 1234567891/1000000)
                             ("Bank" -1234567891/1000000 -1234567891/1000000)))
      a)))

(define (portfolio-misc-tests)
  (test-group-with-cleanup "portfolio-share-digits"
    (begin
      (create-fraction-book)
      (test-combos
       "portfolio: share decimal places"
       (cartesian '(0 2 6 9))
       (match-lambda
         ((digits)
          (let ((row (row-for (render-sxml
                               portfolio-uuid
                               `(("General" "Share decimal places" ,digits)))
                              "FRAC")))
            (mismatch 'units (list-ref fraction-digits digits) (fourth row)))))))
    (teardown))

  (test-group-with-cleanup "portfolio-misc"
    (let* ((bk (create-matrix-book)))
      (test-equal "portfolio: column headers"
        '("Account" "Symbol" "Listing" "Units" "Price" "Value")
        (header-row (render-sxml portfolio-uuid '())))
      ;; an empty selection is replaced by the option's default
      (test-equal "portfolio: empty account selection falls back to default"
        (map car (data-rows (render-sxml portfolio-uuid '())))
        (map car (data-rows (render-sxml portfolio-uuid '(("Accounts" "Accounts" ()))))))
      (call-with-values
          (lambda ()
            (render-report portfolio-uuid
                           `(("General" "Report name" "My Holdings")
                             ,(date-setting 'dividend))))
        (lambda (document sxml)
          (test-equal "portfolio: title is report name and date"
            (string-append "My Holdings " (qof-print-date (assq-ref dates 'dividend)))
            (gnc:html-document-title document))))
      (test-equal "portfolio: relative date 'today' is accepted"
        "50.00"
        (fourth (row-for (render-sxml portfolio-uuid
                                      '(("General" "Date" (relative . today))))
                         "ACME")))
      (test-equal "portfolio: report date includes that day's transactions"
        "200.00"
        (fourth (row-for (render-sxml
                          portfolio-uuid
                          `(("General" "Date" (absolute . ,(dmy 10 3 2000)))))
                         "ACME"))))
    (teardown)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; advanced-portfolio.scm: independent model of ACME

;; All figures in US$. Returns an alist of the quantities before
;; currency conversion.
(define (acme-model date source basis-method prefer-pricelist fees)
  (let* ((shares (acme-shares date))
         (sold? (memq date '(after-sale dividend)))
         (bought? (not (eq? date 'before-any)))
         (include? (eq? fees 'include-in-basis))
         (ignore? (eq? fees 'ignore-brokerage))
         ;; per-share cost of the two lots
         (lot1 (if include? 101/10 10))
         (lot2 (if include? 202/10 20))
         (basis (cond ((not bought?) 0)
                      ((not sold?) (* 100 (+ lot1 lot2)))
                      (else (* 50 (case basis-method
                                    ((average-basis) (/ (+ lot1 lot2) 2))
                                    ((fifo-basis) lot2)
                                    ((filo-basis) lot1))))))
         (total-fees (cond ((not bought?) 0) (sold? 60) (else 30)))
         (money-in (cond ((not bought?) 0) (ignore? 3000) (else 3030)))
         (money-out (cond ((not sold?) 0) (ignore? 4500) (else 4470)))
         (proceeds (if include? 4470 4500))
         (sale-gain (if sold? (- proceeds (- (* 100 (+ lot1 lot2)) basis)) 0))
         (realized (if (eq? fees 'include-in-gain) (- sale-gain total-fees) sale-gain))
         (db-price (if (eq? source 'pricedb-latest)
                       40
                       (case date ((before-any two-buys) 12) ((after-sale) 32) (else 40))))
         ;; price from the most recent trade. 'pricedb-latest looks up to
         ;; TODAY, not to the report date.
         (txn-price (cond ((eq? source 'pricedb-latest) 30)
                          ((eq? date 'before-any) #f)
                          ((eq? date 'two-buys) 20)
                          (else 30)))
         (use-txn? (and (not prefer-pricelist) txn-price #t))
         (price (if use-txn? txn-price db-price))
         (value (* shares price))
         (unrealized (- value basis))
         (income (if (eq? date 'dividend) 50 0)))
    `((shares . ,shares) (price . ,price) (use-txn . ,use-txn?)
      (basis . ,basis) (value . ,value) (money-in . ,money-in)
      (money-out . ,money-out) (realized . ,realized) (unrealized . ,unrealized)
      (income . ,income) (brokerage . ,total-fees))))

;; expected ACME row with every display column on
(define (acme-row model cur rate usd fees)
  (define (ref k) (assq-ref model k))
  (define (m k) (money cur (* rate (ref k))))
  (let* ((gain (+ (ref 'realized) (ref 'unrealized)))
         (total (+ gain (ref 'income))))
    `("ACME" "ACME" "NYSE"
      ,(if (zero? (ref 'shares)) "0.00" (format #f "~a.00" (ref 'shares)))
      ;; a trade price is shown converted, a price db entry in its own currency
      ,(if (ref 'use-txn) (m 'price) (money usd (ref 'price)))
      ,(if (ref 'use-txn) "*" "")
      ,(m 'basis) ,(m 'value) ,(m 'money-in) ,(m 'money-out)
      ,(m 'realized) ,(m 'unrealized) ,(money cur (* rate gain))
      ,(percent gain (ref 'money-in))
      ,(m 'income)
      ,@(if (eq? fees 'ignore-brokerage) '() (list (m 'brokerage)))
      ,(money cur (* rate total))
      ,(percent total (ref 'money-in)))))

;; drop the columns belonging to display options which are off. Column 0
;; is the account; 1-4 are symbol, listing, shares, price.
(define (project row flags)
  (cons (car row)
        (append (filter-map (lambda (cell on?) (and on? cell))
                            (take (cdr row) 4) flags)
                (drop row 5))))

(define (expected-headers flags fees)
  (project `("Account" "Symbol" "Listing" "Shares" "Price" ""
             "Basis" "Value" "Money In" "Money Out" "Realized Gain"
             "Unrealized Gain" "Total Gain" "Rate of Gain" "Income"
             ,@(if (eq? fees 'ignore-brokerage) '() '("Brokerage Fees"))
             "Total Return" "Rate of Return")
           flags))

(define (display-settings flags)
  (map (lambda (name flag) (list "Display" name flag))
       '("Show ticker symbols" "Show listings"
         "Show number of shares" "Show prices")
       flags))

(define (advanced-settings date cur source basis prefer fees include-empty accounts)
  `(,(date-setting date)
    ("General" "Report's currency" ,cur)
    ("General" "Price Source" ,source)
    ("General" "Basis calculation method" ,basis)
    ("General" "Set preference for price list data" ,prefer)
    ("General" "How to report brokerage fees" ,fees)
    ("Accounts" "Include accounts with no shares" ,include-empty)
    ("Accounts" "Accounts" ,accounts)))

;; each group varies only the options which interact
(define (advanced-matrix-tests)
  (test-group-with-cleanup "advanced-matrix"
    (let* ((bk (create-matrix-book))
           (usd (book-usd bk))
           (aud (book-aud bk))
           (accounts (list (book-account bk "ACME") (book-account bk "EMPTY")))
           (all-on '(#t #t #t #t)))
      (define check
        (match-lambda
          ((date cur-key source basis prefer fees include-empty flags)
           (let* ((cur (if (eq? cur-key 'usd) usd aud))
                  (rate (if (eq? cur-key 'usd) 1 3/2))
                  (sxml (render-sxml
                         advanced-uuid
                         (append (advanced-settings date cur source basis prefer
                                                    fees include-empty accounts)
                                 (display-settings flags))))
                  (model (acme-model date source basis prefer fees))
                  (visible? (or include-empty (positive? (assq-ref model 'shares))))
                  (full (acme-row model cur rate usd fees)))
             (or (mismatch 'headers (expected-headers flags fees) (header-row sxml))
                 (mismatch 'accounts
                           (append (if visible? '("ACME") '())
                                   (if include-empty '("EMPTY") '()))
                           (map car (data-rows sxml)))
                 (and visible?
                      (or (mismatch 'acme-row (project full flags)
                                    (car (data-rows sxml)))
                          ;; EMPTY adds nothing, so totals equal ACME's
                          (mismatch 'totals
                                    (append '("Total")
                                            (make-list (count identity flags) "")
                                            '("") (drop full 6))
                                    (total-row sxml))))
                 (mismatch 'dirty-price-footnote
                           (and visible? (assq-ref model 'use-txn))
                           (and (string-contains (page-text sxml)
                                                 "built using transaction pricing")
                                #t)))))))
      (test-combos "advanced: basis method x brokerage fees x currency"
                   (cartesian '(dividend) '(usd aud) '(pricedb-nearest)
                              basis-methods '(#t) fee-methods '(#f) (list all-on))
                   check)
      (test-combos "advanced: price source x price list preference x date"
                   (cartesian (map car dates) '(usd) advanced-sources
                              '(average-basis) booleans '(include-in-basis)
                              '(#t) (list all-on))
                   check)
      ;; all on is covered above: here each column off alone, then all off
      (test-combos "advanced: display columns"
                   (cartesian '(dividend) '(usd) '(pricedb-nearest)
                              '(average-basis) '(#t) '(include-in-basis) '(#f)
                              '((#f #t #t #t) (#t #f #t #t) (#t #t #f #t)
                                (#t #t #t #f) (#f #f #f #f)))
                   check))
    (teardown)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; advanced-portfolio.scm: hand-checked rows, totals, footnotes

(define (advanced-misc-tests)
  (test-group-with-cleanup "advanced-golden"
    (let* ((bk (create-matrix-book))
           (acct (cut book-account bk <>)))
      (define (acme-golden basis fees)
        (car (data-rows
              (render-sxml advanced-uuid
                           `(,(date-setting 'dividend)
                             ("General" "Basis calculation method" ,basis)
                             ("General" "How to report brokerage fees" ,fees)
                             ("Accounts" "Accounts" ,(list (acct "ACME"))))))))
      ;; literal rows, so that the model above is itself anchored
      (test-equal "golden: average, fees in basis"
        '("ACME" "ACME" "NYSE" "50.00" "$40.00" "" "$757.50" "$2,000.00"
          "$3,030.00" "$4,470.00" "$2,197.50" "$1,242.50" "$3,440.00" "113.53%"
          "$50.00" "$60.00" "$3,490.00" "115.18%")
        (acme-golden 'average-basis 'include-in-basis))
      (test-equal "golden: fifo, fees in gain"
        '("ACME" "ACME" "NYSE" "50.00" "$40.00" "" "$1,000.00" "$2,000.00"
          "$3,030.00" "$4,470.00" "$2,440.00" "$1,000.00" "$3,440.00" "113.53%"
          "$50.00" "$60.00" "$3,490.00" "115.18%")
        (acme-golden 'fifo-basis 'include-in-gain))
      (test-equal "golden: filo, fees ignored"
        '("ACME" "ACME" "NYSE" "50.00" "$40.00" "" "$500.00" "$2,000.00"
          "$3,000.00" "$4,500.00" "$2,000.00" "$1,500.00" "$3,500.00" "116.67%"
          "$50.00" "$3,550.00" "118.33%")
        (acme-golden 'filo-basis 'ignore-brokerage))

      ;; BETA was never priced: the trade price is used even when the
      ;; price list is preferred
      (for-each
       (lambda (prefer)
         (let* ((sxml (render-sxml
                       advanced-uuid
                       `(,(date-setting 'dividend)
                         ("General" "Set preference for price list data" ,prefer)
                         ("Accounts" "Accounts" ,(list (acct "BETA"))))))
                (row (car (data-rows sxml))))
           (test-equal (format #f "advanced: unpriced stock, prefer=~a" prefer)
             '("BETA" "BTA" "NASDAQ" "10.00" "$5.00" "*" "$50.00" "$50.00")
             (take row 8))))
       booleans)

      ;; multiple accounts: totals, account subsets and ordering
      (test-combos
       "advanced: multiple accounts x fees x include-empty"
       (cartesian '(average-basis) fee-methods booleans)
       (match-lambda
         ((basis fees include-empty)
          (let* ((render (lambda (names)
                           (render-sxml
                            advanced-uuid
                            `(,(date-setting 'dividend)
                              ("General" "Basis calculation method" ,basis)
                              ("General" "How to report brokerage fees" ,fees)
                              ("Accounts" "Include accounts with no shares" ,include-empty)
                              ("Accounts" "Accounts" ,(map acct names))))))
                 (all (render '("ACME" "BETA" "EMPTY" "GONE")))
                 (model (acme-model 'dividend 'pricedb-nearest basis #t fees))
                 (ref (cut assq-ref model <>))
                 (usd (book-usd bk))
                 ;; BETA: basis 50, value 50, money-in 50
                 ;; GONE: money in 100, out 150, realized 50 -- only
                 ;; counted when its row is shown
                 (g (if include-empty 1 0))
                 (basis-total (+ (ref 'basis) 50))
                 (value-total (+ (ref 'value) 50))
                 (in (+ (ref 'money-in) 50 (* g 100)))
                 (out (+ (ref 'money-out) (* g 150)))
                 (realized (+ (ref 'realized) (* g 50)))
                 (gain (+ realized (ref 'unrealized)))
                 (ret (+ gain 50))
                 (m (cut money usd <>)))
            (or (mismatch 'accounts
                          (if include-empty '("ACME" "BETA" "EMPTY" "GONE") '("ACME" "BETA"))
                          (map car (data-rows all)))
                (mismatch 'order '("BETA" "ACME")
                          (map car (data-rows (render '("BETA" "ACME")))))
                (mismatch 'totals
                          `("Total" "" "" "" "" ""
                            ,(m basis-total) ,(m value-total) ,(m in) ,(m out)
                            ,(m realized) ,(m (ref 'unrealized)) ,(m gain)
                            ,(percent gain in) ,(m 50)
                            ,@(if (eq? fees 'ignore-brokerage) '() (list (m 60)))
                            ,(m ret) ,(percent ret in))
                          (total-row all)))))))

      ;; an empty selection is replaced by the option's default
      (test-equal "advanced: empty account selection falls back to default"
        (map car (data-rows (render-sxml advanced-uuid '())))
        (map car (data-rows (render-sxml advanced-uuid '(("Accounts" "Accounts" ()))))))
      (call-with-values
          (lambda ()
            (render-report advanced-uuid
                           `(("General" "Report name" "My Gains")
                             ,(date-setting 'dividend))))
        (lambda (document sxml)
          (test-equal "advanced: title is report name and date"
            (string-append "My Gains " (qof-print-date (assq-ref dates 'dividend)))
            (gnc:html-document-title document))))
      (test-equal "advanced: relative date 'today' is accepted"
        "50.00"
        (fourth (car (data-rows
                      (render-sxml advanced-uuid
                                   `(("General" "Date" (relative . today))
                                     ("Accounts" "Accounts" ,(list (acct "ACME")))))))))
      (test-equal "advanced: report date includes that day's sale"
        "50.00"
        (fourth (car (data-rows
                      (render-sxml advanced-uuid
                                   `(("General" "Date" (absolute . ,(dmy 10 6 2000)))
                                     ("Accounts" "Accounts" ,(list (acct "ACME"))))))))))
    (teardown))

  (test-group-with-cleanup "advanced-share-digits"
    (begin
      (create-fraction-book)
      (test-combos
       "advanced: share decimal places"
       (cartesian '(0 2 6 9))
       (match-lambda
         ((digits)
          (mismatch 'shares (list-ref fraction-digits digits)
                    (fourth (car (data-rows
                                  (render-sxml
                                   advanced-uuid
                                   `(("Display" "Share decimal places" ,digits)))))))))))
    (teardown)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; advanced-portfolio.scm: accounting scenarios
;;
;; Each scenario is one stock account in its own book, valued from a
;; single price db entry, and is run through all 9 combinations of
;; basis method and brokerage handling. The expectation procedure
;; returns (basis value money-in money-out realized income fees).

(define (scenario-row sxml)
  (let* ((header (header-row sxml))
         (row (car (data-rows sxml)))
         (cell (lambda (title)
                 (let ((i (list-index (cut string=? title <>) header)))
                   (and i (list-ref row i))))))
    (map cell '("Shares" "Basis" "Value" "Money In" "Money Out"
                "Realized Gain" "Income" "Brokerage Fees"))))

(define (expected-scenario-row shares expected fees)
  (match expected
    ((basis value in out realized income brokerage)
     (let ((m (cut money (gnc-default-currency) <>)))
       (list shares (m basis) (m value) (m in) (m out) (m realized) (m income)
             (and (not (eq? fees 'ignore-brokerage)) (m brokerage)))))))

;; setup: (lambda (env accounts) ...) posting to account "XYZ"
(define* (scenario name setup price shares expect #:key (extra-accounts '()))
  (test-group-with-cleanup name
    (call-with-values (lambda () (make-accounts (cons "XYZ" extra-accounts)))
      (lambda (env a)
        (setup env a)
        (if price (add-price "XYZ" a 1 12 2000 price))
        (test-combos
         (format #f "~a: basis x fees" name)
         (cartesian basis-methods fee-methods)
         (match-lambda
           ((basis fees)
            (let ((sxml (render-sxml
                         advanced-uuid
                         `(("General" "Date" (absolute . ,(dmy 31 12 2000)))
                           ("General" "Basis calculation method" ,basis)
                           ("General" "How to report brokerage fees" ,fees)
                           ("Accounts" "Include accounts with no shares" #t)
                           ("Accounts" "Accounts" ,(list (assoc-ref a "XYZ")))))))
              (mismatch 'row
                        (expected-scenario-row shares (expect basis fees) fees)
                        (scenario-row sxml))))))))
    (teardown)))

(define (by-method basis average fifo filo)
  (case basis ((average-basis) average) ((fifo-basis) fifo) (else filo)))

(define (buy env a month shares cost)
  (post env a 1 month 2000 `(("XYZ" ,cost ,shares) ("Bank" ,(- cost) ,(- cost)))))

(define (sell env a month shares proceeds)
  (post env a 1 month 2000
        `(("XYZ" ,(- proceeds) ,(- shares)) ("Bank" ,proceeds ,proceeds))))

(define (no-account-tests)
  ;; the only way to reach the warning is a book with no accounts at all
  (test-group-with-cleanup "no-accounts"
    (begin
      (gnc-get-current-book)
      (for-each
       (match-lambda
         ((report uuid)
          (let ((sxml (render-sxml uuid '())))
            (test-equal (format #f "~a: empty book gives no table" report)
              '() (table-rows sxml))
            (test-assert (format #f "~a: empty book gives a warning" report)
              (string-contains (page-text sxml) "No accounts selected")))))
       `(("portfolio" ,portfolio-uuid) ("advanced" ,advanced-uuid))))
    (teardown)))

;; a user-booked gain split (no shares, only value) affects the two
;; trade-derived price sources differently
(define (portfolio-gain-split-tests)
  (test-group-with-cleanup "portfolio-gain-split"
    (call-with-values (lambda () (make-accounts '("XYZ")))
      (lambda (env a)
        (buy env a 1 10 100)
        (sell env a 2 5 80)
        (post env a 1 2 2000 '(("XYZ" 30 0) ("Income" -30 -30)))
        (for-each
         (match-lambda
           ((source price value)
            (test-equal (format #f "portfolio: gain split with ~a" source)
              (list price value)
              (drop (row-for (render-sxml portfolio-uuid
                                          `(("General" "Price Source" ,source)))
                             "XYZ")
                    4))))
         ;; average-cost: (100 - 80 + 30) / 5
         ;; weighted-average: (100 + 80) / 15, gain split ignored
         '((average-cost "$10.00" "$50.00")
           (weighted-average "$12.00" "$60.00")))))
    (teardown)))

(define (advanced-scenario-tests)
  ;; lot consumption: smaller than, equal to and larger than a lot
  (for-each
   (match-lambda
     ((sold remaining fifo-basis filo-basis)
      (scenario
       (format #f "sell ~a of lots 10@1 + 10@3" sold)
       (lambda (env a)
         (buy env a 1 10 10)
         (buy env a 2 10 30)
         (sell env a 3 sold (* 5 sold)))
       5 (format #f "~a.00" remaining)
       (lambda (basis fees)
         (let ((b (by-method basis (* 2 remaining) fifo-basis filo-basis)))
           (list b (* 5 remaining) 40 (* 5 sold) (- (* 5 sold) (- 40 b)) 0 0))))))
   ;; sold remaining fifo-basis filo-basis
   '((5 15 35 25)
     (10 10 30 10)
     (15 5 15 5)
     (20 0 0 0)))

  (scenario
   "stock split 2:1"
   (lambda (env a)
     (buy env a 1 10 100)
     (buy env a 2 10 300)
     (post env a 1 3 2000 '(("XYZ" 0 20)))
     (sell env a 4 20 400))
   25 "20.00"
   (lambda (basis fees)
     ;; lots after split: 20@5 and 20@15
     (let ((b (by-method basis 200 300 100)))
       (list b 500 400 400 (- 400 (- 400 b)) 0 0))))

  (scenario
   "reverse split 1:2"
   (lambda (env a)
     (buy env a 1 20 200)
     (post env a 1 3 2000 '(("XYZ" 0 -10))))
   25 "10.00"
   (lambda _ (list 200 250 200 0 0 0 0)))

  (scenario
   "gain split and income split added by the user"
   (lambda (env a)
     (buy env a 1 10 100)
     (sell env a 2 5 80)
     (post env a 1 2 2000 '(("XYZ" 30 0) ("Income" -30 -30))))
   20 "5.00"
   ;; the booked capital gain must not be counted again as income
   (lambda _ (list 50 100 100 80 30 0 0)))

  (scenario
   "reinvested dividend"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000 '(("XYZ" 40 2) ("Income" -40 -40))))
   20 "12.00"
   (lambda _ (list 140 240 100 0 0 40 0)))

  (scenario
   "reinvested dividend with brokerage fee"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000 '(("XYZ" 40 2) ("Fees" 5 5) ("Income" -45 -45))))
   20 "12.00"
   (lambda (basis fees)
     (list (if (eq? fees 'include-in-basis) 145 140) 240 100 0
           (if (eq? fees 'include-in-gain) -5 0) 45 5)))

  (scenario
   "reinvested dividend, part left in a broker cash account"
   (lambda (env a)
     (let ((cash (env-create-account env ACCT-TYPE-ASSET (gnc-default-currency)
                                     (assoc-ref a "Broker"))))
       (buy env a 1 10 100)
       (post env (acons "Cash" cash a) 1 3 2000
             '(("XYZ" 90 3) ("Cash" 10 10) ("Income" -100 -100)))))
   20 "13.00"
   (lambda _ (list 190 260 100 0 0 100 0)))

  (scenario
   "dividend with top-up money"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000
           '(("XYZ" 100 5) ("Income" -40 -40) ("Bank" -60 -60))))
   20 "15.00"
   (lambda _ (list 200 300 160 0 0 40 0)))

  (scenario
   "income and expense matched by account name under the parent"
   (lambda (env a)
     (let ((div (env-create-account env ACCT-TYPE-INCOME (gnc-default-currency)
                                    (assoc-ref a "Income")))
           (fee (env-create-account env ACCT-TYPE-EXPENSE (gnc-default-currency)
                                    (assoc-ref a "Fees"))))
       (for-each (lambda (acc)
                   (xaccAccountBeginEdit acc)
                   (xaccAccountSetName acc "XYZ")
                   (xaccAccountCommitEdit acc))
                 (list div fee))
       (let ((a* (cons* (cons "Div" div) (cons "Fee" fee) a)))
         (buy env a 1 10 100)
         (post env a* 1 3 2000 '(("Div" -25 -25) ("Broker" 25 25)))
         (post env a* 1 4 2000 '(("Fee" 4 4) ("Broker" -4 -4))))))
   20 "10.00"
   (lambda (basis fees)
     (list 100 200 100 0 (if (eq? fees 'include-in-gain) -4 0) 25 4)))

  (scenario
   "spin-off moves part of the basis out"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000 '(("XYZ" -40 0) ("Bank" 40 40))))
   20 "10.00"
   (lambda _ (list 60 200 100 40 0 0 0)))

  (scenario
   "worthless stock written off"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000 '(("XYZ" 0 -10))))
   20 "0.00"
   (lambda _ (list 0 0 100 0 -100 0 0)))

  (scenario
   "donation of stock to charity"
   (lambda (env a)
     (buy env a 1 10 100)
     (post env a 1 3 2000 '(("XYZ" -75 -5) ("Fees" 75 75))))
   20 "5.00"
   (lambda _ (list 50 100 100 75 25 0 0)))

  (scenario
   "buy and sell with fees, full exit"
   (lambda (env a)
     (post env a 1 1 2000 '(("XYZ" 100 10) ("Fees" 2 2) ("Bank" -102 -102)))
     (post env a 1 2 2000 '(("XYZ" -150 -10) ("Fees" 3 3) ("Bank" 147 147))))
   20 "0.00"
   (lambda (basis fees)
     (case fees
       ((include-in-basis) (list 0 0 102 147 45 0 5))
       ((include-in-gain) (list 0 0 102 147 45 0 5))
       (else (list 0 0 100 150 50 0 5)))))

  ;; a stock with no price anywhere
  (scenario
   "no price at all"
   (lambda (env a)
     (post env a 1 1 2000 '(("XYZ" 0 10))))
   #f "10.00"
   (lambda _ (list 0 10 0 0 0 0 0)))

  (test-group-with-cleanup "no-price-footnote"
    (call-with-values (lambda () (make-accounts '("XYZ")))
      (lambda (env a)
        (post env a 1 1 2000 '(("XYZ" 0 10)))
        (test-combos
         "advanced: no price footnote x price source x prefer"
         (cartesian advanced-sources booleans)
         (match-lambda
           ((source prefer)
            (let ((sxml (render-sxml
                         advanced-uuid
                         `(("General" "Price Source" ,source)
                           ("General" "Set preference for price list data" ,prefer)))))
              (or (mismatch 'marker "**" (sixth (car (data-rows sxml))))
                  (mismatch 'footnote #t
                            (and (string-contains (page-text sxml)
                                                  "a price of 1 has been used")
                                 #t)))))))))
    (teardown))

  ;; selling short then buying back to exactly zero divides by zero
  ;; under average cost only
  (test-group-with-cleanup "overflow"
    (call-with-values (lambda () (make-accounts '("XYZ")))
      (lambda (env a)
        (buy env a 1 10 100)
        (sell env a 2 20 200)
        (buy env a 3 10 100)
        (test-combos
         "advanced: negative balance error x basis x fees"
         (cartesian basis-methods fee-methods)
         (match-lambda
           ((basis fees)
            (let ((text (page-text
                         (render-sxml
                          advanced-uuid
                          `(("General" "Basis calculation method" ,basis)
                            ("General" "How to report brokerage fees" ,fees)
                            ("Accounts" "Include accounts with no shares" #t))))))
              (mismatch 'error-shown
                        (eq? basis 'average-basis)
                        (and (string-contains text "There is an error processing") #t))))))))
    (teardown)))
