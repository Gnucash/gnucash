(use-modules (gnucash app-utils))
(use-modules (srfi srfi-64))
(use-modules (tests srfi64-extras))
(use-modules (gnucash qif-import))

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-qif-file-dates")
  (test-ambiguous-date-reparse)
  (test-end "test-qif-file-dates"))

(define (transaction-dates qif-file)
  (map qif-xtn:date (qif-file:xtns qif-file)))

(define (transaction-date-strings qif-file)
  (map qif-xtn:datestr (qif-file:xtns qif-file)))

(define (ambiguous-date-fixture)
  (let* ((qif-file (make-qif-file))
         (xtn (make-qif-xtn)))
    (qif-xtn:set-datestr! xtn "10/11/2026")
    (qif-file:add-xtn! qif-file xtn)
    qif-file))

(define (test-ambiguous-date-reparse)
  (let* ((qif-file (ambiguous-date-fixture))
         (raw-dates '("10/11/2026")))
    ;; The fixture starts with raw date text and no parsed date.
    (test-equal "raw date string is present" raw-dates
      (transaction-date-strings qif-file))
    (test-equal "parsed date is unset before parsing" '(#f)
      (transaction-dates qif-file))

    ;; Initial parsing detects both day-month-year and month-day-year.
    (let* ((parse-result (qif-file:parse-fields qif-file #f))
           (parse-errors
            (and (pair? parse-result) (cdr parse-result)))
           (date-formats
            (and parse-errors
                 (qif-file:parse-fields-results parse-errors 'date))))
      (test-equal "ambiguous date formats reported" '(m-d-y d-m-y)
        date-formats)
      (test-equal "ambiguous date string remains intact after parsing"
        raw-dates (transaction-date-strings qif-file))
      (test-equal "ambiguous date remains unparsed" '(#f)
        (transaction-dates qif-file))

      ;; Selecting a format populates the parsed date.
      (test-equal "day-month-year reparse succeeds" #t
        (qif-file:reparse-dates qif-file 'd-m-y))
      (test-equal "date after day-month-year selection" '((10 11 2026))
        (transaction-dates qif-file))
      (test-equal "raw date survives first reparse" raw-dates
        (transaction-date-strings qif-file))

      ;; Changing the choice reparses from the original date string.
      (test-equal "changing to month-day-year reparses successfully" #t
        (qif-file:reparse-dates qif-file 'm-d-y))
      (test-equal "date after changing to month-day-year" '((11 10 2026))
        (transaction-dates qif-file))
      (test-equal "raw date survives changed reparse" raw-dates
        (transaction-date-strings qif-file)))))
