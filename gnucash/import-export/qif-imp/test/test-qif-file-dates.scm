(use-modules (gnucash app-utils))
(use-modules (gnucash core-utils))
(use-modules (srfi srfi-64))
(use-modules (tests srfi64-extras))
(use-modules (gnucash qif-import))

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-qif-file-dates")
  (test-ambiguous-date-unparsed)
  (test-selected-format-parses-raw-dates)
  (test-changed-format-reparses-dates)
  (test-date-format-routing-matrix)
  (test-incompatible-date-formats)
  (test-invalid-date-values)
  (test-formats-reporter-narrowed-candidates)
  (test-formats-reporter-no-values)
  (test-formats-reporter-no-matches)
  (test-formats-reporter-ambiguity)
  (test-end "test-qif-file-dates"))

(define check-and-parse-field
  (@@ (gnucash qif-import qif-file) check-and-parse-field))

(define (transaction-dates qif-file)
  (map qif-xtn:date (qif-file:xtns qif-file)))

(define (transaction-date-strings qif-file)
  (map qif-xtn:datestr (qif-file:xtns qif-file)))

(define (price-dates qif-file)
  (map qif-price:date (qif-file:prices qif-file)))

(define (price-date-strings qif-file)
  (map qif-price:datestr (qif-file:prices qif-file)))

;; Each call returns fresh records so tests don't share mutated QIF state.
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

(define (date-error-value parse-result)
  (and (pair? parse-result)
       (qif-file:parse-fields-results (cdr parse-result) 'date)))

;; Test one ambiguous input at a time through parse-fields.
(define (test-ambiguous-date-case label date expected-formats)
  (let* ((qif-file (make-date-fixture date date))
         (parse-result (qif-file:parse-fields qif-file #f)))
    (test-equal (string-append label ": candidate formats")
      expected-formats (date-error-value parse-result))
    (test-equal (string-append label ": transaction date stays unset")
      '(#f) (transaction-dates qif-file))
    (test-equal (string-append label ": price date stays unset")
      '(#f) (price-dates qif-file))
    (test-equal (string-append label ": transaction text is retained")
      (list date) (transaction-date-strings qif-file))
    (test-equal (string-append label ": price text is retained")
      (list date) (price-date-strings qif-file))))

(define (test-ambiguous-date-unparsed)
  ;; Cover both day/month/year and year/day/month ambiguity, with both
  ;; two-digit and four-digit years.
  (for-each
   (lambda (case) (apply test-ambiguous-date-case case))
   '(("ambiguous four-digit trailing year" "10/11/2026" (m-d-y d-m-y))
     ("ambiguous two-digit trailing year" "10/11/84" (m-d-y d-m-y))
     ("ambiguous four-digit leading year" "2026/10/11" (y-m-d y-d-m))
     ("ambiguous two-digit leading year" "34/10/11" (y-m-d y-d-m)))))

;; Parse fresh raw date strings using a format that has already been selected.
(define (test-selected-format-case label date format expected-date)
  (let ((qif-file (make-date-fixture date date)))
    (test-equal (string-append label ": reparse succeeds") #t
      (qif-file:reparse-dates qif-file format))
    (test-equal (string-append label ": transaction date")
      (list expected-date) (transaction-dates qif-file))
    (test-equal (string-append label ": price date")
      (list expected-date) (price-dates qif-file))
    (test-equal (string-append label ": raw transaction text remains")
      (list date) (transaction-date-strings qif-file))
    (test-equal (string-append label ": raw price text remains")
      (list date) (price-date-strings qif-file))))

(define (test-selected-format-parses-raw-dates)
  (test-selected-format-case "selected d-m-y with four-digit year"
    "10/11/2026" 'd-m-y '(10 11 2026))
  (test-selected-format-case "selected m-d-y with two-digit year"
    "10/11/26" 'm-d-y '(11 10 2026)))

;; Seed the previous parsed values directly so this test exercises only the
;; format-change reparse, not the earlier parse-fields call.
(define (test-changed-format-case label date previous-date new-format expected-date)
  (let* ((qif-file (make-date-fixture date date))
         (xtn (car (qif-file:xtns qif-file)))
         (price (car (qif-file:prices qif-file))))
    (qif-xtn:set-date! xtn previous-date)
    (qif-price:set-date! price previous-date)
    (test-equal (string-append label ": reparse succeeds") #t
      (qif-file:reparse-dates qif-file new-format))
    (test-equal (string-append label ": transaction date is updated")
      (list expected-date) (transaction-dates qif-file))
    (test-equal (string-append label ": price date is updated")
      (list expected-date) (price-dates qif-file))
    (test-equal (string-append label ": transaction text is unchanged")
      (list date) (transaction-date-strings qif-file))
    (test-equal (string-append label ": price text is unchanged")
      (list date) (price-date-strings qif-file))))

(define (test-changed-format-reparses-dates)
  (test-changed-format-case "change d-m-y to m-d-y, four-digit year"
    "10/11/2026" '(10 11 2026) 'm-d-y '(11 10 2026))
  (test-changed-format-case "change d-m-y to m-d-y, two-digit year"
    "10/11/26" '(10 11 2026) 'm-d-y '(11 10 2026)))

;; A unique date in one record group must narrow the shared candidate list
;; enough to parse an ambiguous date in the other group. Each table row gets
;; a fresh file and makes one parse-fields call.
(define (test-date-format-routing-case label transaction-date price-date
                                       expected-transaction-date expected-price-date)
  (let* ((qif-file (make-date-fixture transaction-date price-date))
         (parse-result (qif-file:parse-fields qif-file #f)))
    (test-equal (string-append label ": parsing succeeds") '() parse-result)
    (test-equal (string-append label ": transaction date")
      (list expected-transaction-date) (transaction-dates qif-file))
    (test-equal (string-append label ": price date")
      (list expected-price-date) (price-dates qif-file))))

(define (test-date-format-routing-matrix)
  ;; The two-digit years are chosen to avoid accidental matches in the other
  ;; year position: 84 cannot be a day/month, while 34 cannot be a day/month
  ;; when it appears in the leading year position. The parser maps them to
  ;; 1984 and 2034 respectively.
  (for-each
   (lambda (case) (apply test-date-format-routing-case case))
   '(;; d-m-y uniquely identified by the transaction or price date.
     ("d-m-y, two-digit year, transaction narrows price"
      "13/11/84" "10/11/84" (13 11 1984) (10 11 1984))
     ("d-m-y, two-digit year, price narrows transaction"
      "10/11/84" "13/11/84" (10 11 1984) (13 11 1984))
     ("d-m-y, four-digit year, transaction narrows price"
      "13/11/2026" "10/11/2026" (13 11 2026) (10 11 2026))
     ("d-m-y, four-digit year, price narrows transaction"
      "10/11/2026" "13/11/2026" (10 11 2026) (13 11 2026))
     ;; m-d-y unique examples use 20 as the day, which cannot be a month.
     ("m-d-y, two-digit year, transaction narrows price"
      "11/20/84" "10/11/84" (20 11 1984) (11 10 1984))
     ("m-d-y, two-digit year, price narrows transaction"
      "10/11/84" "11/20/84" (11 10 1984) (20 11 1984))
     ("m-d-y, four-digit year, transaction narrows price"
      "11/20/2026" "10/11/2026" (20 11 2026) (11 10 2026))
     ("m-d-y, four-digit year, price narrows transaction"
      "10/11/2026" "11/20/2026" (11 10 2026) (20 11 2026))
     ;; y-m-d unique examples keep the month in the second position.
     ("y-m-d, two-digit year, transaction narrows price"
      "34/11/13" "34/10/11" (13 11 2034) (11 10 2034))
     ("y-m-d, two-digit year, price narrows transaction"
      "34/10/11" "34/11/13" (11 10 2034) (13 11 2034))
     ("y-m-d, four-digit year, transaction narrows price"
      "2026/11/13" "2026/10/11" (13 11 2026) (11 10 2026))
     ("y-m-d, four-digit year, price narrows transaction"
      "2026/10/11" "2026/11/13" (11 10 2026) (13 11 2026))
     ;; y-d-m unique examples keep the day in the second position.
     ("y-d-m, two-digit year, transaction narrows price"
      "34/13/11" "34/10/11" (13 11 2034) (10 11 2034))
     ("y-d-m, two-digit year, price narrows transaction"
      "34/10/11" "34/13/11" (10 11 2034) (13 11 2034))
     ("y-d-m, four-digit year, transaction narrows price"
      "2026/13/11" "2026/10/11" (13 11 2026) (10 11 2026))
     ("y-d-m, four-digit year, price narrows transaction"
      "2026/10/11" "2026/13/11" (10 11 2026) (13 11 2026)))))

(define (test-date-error-case label transaction-date price-date expected-date-error
                               expected-transaction-dates expected-price-dates)
  (let* ((qif-file (make-date-fixture transaction-date price-date))
         (parse-result (qif-file:parse-fields qif-file #f)))
    (test-assert (string-append label ": parsing fails")
      (and (pair? parse-result) (eq? (car parse-result) #f)))
    (test-equal (string-append label ": date error is reported")
      expected-date-error (date-error-value parse-result))
    (test-equal (string-append label ": transaction date side effect")
      expected-transaction-dates (transaction-dates qif-file))
    (test-equal (string-append label ": price date side effect")
      expected-price-dates (price-dates qif-file))))

(define (test-incompatible-date-formats)
  ;; Exercise conflicting orderings with either record group providing each
  ;; interpretation, using both two-digit and four-digit years.
  (for-each
   (lambda (case) (apply test-date-error-case case))
   `(("d-m-y transaction conflicts with m-d-y price, two-digit year"
      "20/11/84" "11/20/84" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((20 11 1984)))
     ("m-d-y transaction conflicts with d-m-y price, two-digit year"
      "11/20/84" "20/11/84" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((20 11 1984)))
     ("d-m-y transaction conflicts with m-d-y price, four-digit year"
      "20/11/2026" "11/20/2026" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((20 11 2026)))
     ("m-d-y transaction conflicts with d-m-y price, four-digit year"
      "11/20/2026" "20/11/2026" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((20 11 2026)))
     ("y-m-d transaction conflicts with y-d-m price, two-digit year"
      "34/11/13" "34/13/11" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((13 11 2034)))
     ("y-d-m transaction conflicts with y-m-d price, two-digit year"
      "34/13/11" "34/11/13" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((13 11 2034)))
     ("y-m-d transaction conflicts with y-d-m price, four-digit year"
      "2026/11/13" "2026/13/11" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((13 11 2026)))
     ("y-d-m transaction conflicts with y-m-d price, four-digit year"
      "2026/13/11" "2026/11/13" ,(G_ "Unrecognized or inconsistent format.")
      (#f) ((13 11 2026))))))

(define (test-invalid-date-values)
  ;; Invalid day/month components must be detected regardless of which group
  ;; contains the bad value or whether the year has two or four digits.
  (for-each
   (lambda (case) (apply test-date-error-case case))
   `(("invalid transaction first component, two-digit year" "32/11/84" "10/11/84"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid price first component, two-digit year" "10/11/84" "32/11/84"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid transaction second component, two-digit year" "11/32/84" "10/11/84"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid price second component, two-digit year" "10/11/84" "11/32/84"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid transaction first component, four-digit year" "32/11/2026" "10/11/2026"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid price first component, four-digit year" "10/11/2026" "32/11/2026"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid transaction second component, four-digit year" "11/32/2026" "10/11/2026"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f))
     ("invalid price second component, four-digit year" "10/11/2026" "11/32/2026"
      ,(G_ "Unrecognized or inconsistent format.") (#f) (#f)))))

;; Keep the helper invocation focused on its callback contract. The objects
;; below are vectors with a raw value in slot 0 and a parsed value in slot 1.
(define (run-check-and-parse-field getter setter checker formats parser objects
                                   on-error errorproc formats-reporter)
  (check-and-parse-field getter setter equal? checker formats parser objects
                         (lambda (value) value) on-error errorproc 'date
                         (lambda (fraction) #t) formats-reporter))

(define (test-formats-reporter-narrowed-candidates)
  (let* ((objects (list (vector "narrow-to-two" #f)
                        (vector "narrow-to-one" #f)))
         (callback-reports '())
         (parse-count 0)
         (setter-count 0)
         (checker
          (lambda (value formats)
            (cond
             ((string=? value "narrow-to-two") '(d-m-y m-d-y))
             ((string=? value "narrow-to-one")
              (if (memq 'd-m-y formats) '(d-m-y) '())))))
         (result
          (run-check-and-parse-field
           (lambda (object) (vector-ref object 0))
           (lambda (object value)
             (set! setter-count (+ setter-count 1))
             (vector-set! object 1 value))
           checker '(d-m-y m-d-y y-m-d)
           (lambda (value format)
             (set! parse-count (+ parse-count 1))
             (list value format))
           objects 'error-on-ambiguity
           (lambda (type value) #t)
           (lambda (formats has-values?)
             (set! callback-reports
                   (cons (list formats has-values? parse-count setter-count)
                         callback-reports))))))
    (test-equal "formats-reporter case succeeds" #t result)
    (test-equal "formats-reporter is called once after all checks and before parsing"
      '(((d-m-y) #t 0 0)) callback-reports)
    (test-equal "both objects are parsed using the remaining format" 2 parse-count)
    (test-equal "both parsed values are set"
      '(("narrow-to-two" d-m-y) ("narrow-to-one" d-m-y))
      (map (lambda (object) (vector-ref object 1)) objects))))

(define (test-formats-reporter-no-values)
  (let* ((objects (list (vector #f #f) (vector #f #f)))
         (callback-reports '())
         (checker-count 0)
         (parse-count 0)
         (setter-count 0)
         (result
          (run-check-and-parse-field
           (lambda (object) (vector-ref object 0))
           (lambda (object value)
             (set! setter-count (+ setter-count 1))
             (vector-set! object 1 value))
           (lambda (value formats)
             (set! checker-count (+ checker-count 1))
             formats)
           '(d-m-y m-d-y)
           (lambda (value format)
             (set! parse-count (+ parse-count 1))
             (list value format))
           objects 'error-on-ambiguity
           (lambda (type value) #t)
           (lambda (formats has-values?)
             (set! callback-reports
                   (cons (list formats has-values?) callback-reports))))))
    (test-equal "formats-reporter with no values succeeds" #t result)
    (test-equal "formats-reporter receives unchanged formats and false"
      '(((d-m-y m-d-y) #f)) callback-reports)
    (test-equal "checker is skipped when no values are present" 0 checker-count)
    (test-equal "parser and setter are skipped when no values are present"
      '(0 0) (list parse-count setter-count))))

(define (test-formats-reporter-no-matches)
  (let* ((objects (list (vector "invalid" #f)))
         (callback-reports '())
         (errors '())
         (parse-count 0)
         (result
          (run-check-and-parse-field
           (lambda (object) (vector-ref object 0))
           (lambda (object value) (vector-set! object 1 value))
           (lambda (value formats) '())
           '(d-m-y m-d-y)
           (lambda (value format)
             (set! parse-count (+ parse-count 1))
             (list value format))
           objects 'error-on-ambiguity
           (lambda (type value) (set! errors (cons (list type value) errors)))
           (lambda (formats has-values?)
             (set! callback-reports
                   (cons (list formats has-values?) callback-reports))))))
    (test-equal "formats-reporter with no matches fails" #f result)
    (test-equal "formats-reporter receives empty formats and true"
      '((() #t)) callback-reports)
    (test-assert "no-match error is reported"
      (and (= 1 (length errors))
           (eq? (caar errors) 'date)
           (string? (cadar errors))))
    (test-equal "parser is skipped when no formats match" 0 parse-count)))

(define (test-formats-reporter-ambiguity)
  (let* ((objects (list (vector "ambiguous" #f)))
         (callback-reports '())
         (errors '())
         (setter-count 0)
         (result
          (run-check-and-parse-field
           (lambda (object) (vector-ref object 0))
           (lambda (object value)
             (set! setter-count (+ setter-count 1))
             (vector-set! object 1 value))
           (lambda (value formats) '(d-m-y m-d-y))
           '(d-m-y m-d-y y-m-d)
           (lambda (value format) (list value format))
           objects 'error-on-ambiguity
           (lambda (type value) (set! errors (cons (list type value) errors)))
           (lambda (formats has-values?)
             (set! callback-reports
                   (cons (list formats has-values? setter-count)
                         callback-reports))))))
    (test-equal "ambiguous formats are deferred successfully" #t result)
    (test-equal "formats-reporter receives both surviving candidates"
      '(((d-m-y m-d-y) #t 0)) callback-reports)
    (test-equal "ambiguity is reported with the surviving candidates"
      '((date (d-m-y m-d-y))) errors)
    (test-equal "ambiguous value is not set" '(#f)
      (map (lambda (object) (vector-ref object 1)) objects))))
