(use-modules (gnucash app-utils))
(use-modules (gnucash core-utils))
(use-modules (srfi srfi-64))
(use-modules (tests srfi64-extras))
(use-modules (gnucash qif-import))

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-qif-file-dates")
  (test-ambiguous-date-reparse)
  (test-ambiguous-prices-resolved-by-transactions)
  (test-incompatible-price-transaction-dates)
  (test-end "test-qif-file-dates"))

(define (transaction-dates qif-file)
  (map qif-xtn:date (qif-file:xtns qif-file)))

(define (transaction-date-strings qif-file)
  (map qif-xtn:datestr (qif-file:xtns qif-file)))

(define (price-dates qif-file)
  (map qif-price:date (qif-file:prices qif-file)))

(define (price-date-strings qif-file)
  (map qif-price:datestr (qif-file:prices qif-file)))

(define (make-date-fixture transaction-date price-date)
  (let ((qif-file (make-qif-file))
        (xtn (make-qif-xtn))
        (price (make-qif-price)))
    (qif-xtn:set-datestr! xtn transaction-date)
    (qif-price:set-symbol! price "ABC")
    (qif-price:set-share-price! price "100")
    (qif-price:set-datestr! price price-date)
    (qif-file:add-xtn! qif-file xtn)
    (qif-file:add-price! qif-file price)
    qif-file))

(define (ambiguous-date-fixture)
  (make-date-fixture "10/11/2026" "10/11/2026"))

(define (ambiguous-prices-resolved-by-transactions-fixture)
  (make-date-fixture "13/11/2026" "10/11/2026"))

(define (incompatible-price-transaction-dates-fixture)
  (make-date-fixture "20/11/2026" "11/20/2026"))

(define (test-ambiguous-date-reparse)
  (let* ((qif-file (ambiguous-date-fixture))
         (raw-date '("10/11/2026")))
    ;; Both records start with raw date text and no parsed date.
    (test-equal "transaction raw date is present" raw-date
      (transaction-date-strings qif-file))
    (test-equal "price raw date is present" raw-date
      (price-date-strings qif-file))
    (test-equal "transaction date is unset before parsing" '(#f)
      (transaction-dates qif-file))
    (test-equal "price date is unset before parsing" '(#f)
      (price-dates qif-file))

    ;; Initial parsing detects both day-month-year and month-day-year.
    (let* ((parse-result (qif-file:parse-fields qif-file #f))
           (parse-errors
            (and (pair? parse-result) (cdr parse-result)))
           (date-formats
            (and parse-errors
                 (qif-file:parse-fields-results parse-errors 'date))))
      (test-equal "ambiguous date formats reported" '(m-d-y d-m-y)
        date-formats)
      (test-equal "transaction raw date remains intact" raw-date
        (transaction-date-strings qif-file))
      (test-equal "price raw date remains intact" raw-date
        (price-date-strings qif-file))
      (test-equal "transaction date remains unparsed" '(#f)
        (transaction-dates qif-file))
      (test-equal "price date remains unparsed" '(#f)
        (price-dates qif-file))

      ;; Selecting a format parses both records; changing it reparses both.
      (test-equal "day-month-year reparse succeeds" #t
        (qif-file:reparse-dates qif-file 'd-m-y))
      (test-equal "transaction date after day-month-year selection"
        '((10 11 2026)) (transaction-dates qif-file))
      (test-equal "price date after day-month-year selection"
        '((10 11 2026)) (price-dates qif-file))
      (test-equal "raw transaction date survives first reparse" raw-date
        (transaction-date-strings qif-file))
      (test-equal "raw price date survives first reparse" raw-date
        (price-date-strings qif-file))

      (test-equal "changing to month-day-year reparses successfully" #t
        (qif-file:reparse-dates qif-file 'm-d-y))
      (test-equal "transaction date after changing format" '((11 10 2026))
        (transaction-dates qif-file))
      (test-equal "price date after changing format" '((11 10 2026))
        (price-dates qif-file))
      (test-equal "raw transaction date survives changed reparse" raw-date
        (transaction-date-strings qif-file))
      (test-equal "raw price date survives changed reparse" raw-date
        (price-date-strings qif-file)))))

(define (test-ambiguous-prices-resolved-by-transactions)
  (let* ((qif-file (ambiguous-prices-resolved-by-transactions-fixture))
         (parse-result (qif-file:parse-fields qif-file #f)))
    (test-equal "transaction dates resolve price ambiguity" '()
      parse-result)
    (test-equal "transaction date uses day-month-year" '((13 11 2026))
      (transaction-dates qif-file))
    (test-equal "price date uses transaction-resolved format"
      '((10 11 2026)) (price-dates qif-file))))

(define (test-incompatible-price-transaction-dates)
  (let* ((qif-file (incompatible-price-transaction-dates-fixture))
         (parse-result (qif-file:parse-fields qif-file #f))
         (parse-errors (and (pair? parse-result) (cdr parse-result)))
         (date-error
          (and parse-errors
               (qif-file:parse-fields-results parse-errors 'date))))
    (test-assert "incompatible date formats fail parsing"
      (and (pair? parse-result) (eq? (car parse-result) #f)))
    (test-equal "incompatible date formats report the date error"
      (G_ "Unrecognized or inconsistent format.") date-error)))
