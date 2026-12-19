;; SPDX-License-Identifier: GPL-2.0-or-later
;; Civil dates. A period is an inclusive pair of local time64 boundaries.
(define-module (gnucash shell dates)
  #:use-module (gnucash engine)
  #:use-module (gnucash app-utils)
  #:use-module (gnucash app-utils date-utilities)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (shell-period shell-date shell-range previous-period period-unit shift-day shell-error))

(define (shell-error fmt . args)
  (throw 'book-command (apply format #f fmt args)))

(define (shell-date t) (gnc-print-time64 t "%Y-%m-%d"))
(define (shell-range p)
  (format #f "~a through ~a" (shell-date (car p)) (shell-date (cdr p))))

(define (parts t)
  (let ((tm (gnc-localtime t)))
    (list (gnc:date-get-year tm) (gnc:date-get-month tm) (tm:mday tm))))

(define (days y m)
  (case m
    ((2) (if (and (zero? (modulo y 4))
                  (or (not (zero? (modulo y 100))) (zero? (modulo y 400)))) 29 28))
    ((4 6 9 11) 30)
    (else 31)))

(define (civil y m d)
  (unless (and (<= 1400 y 9999) (<= 1 m 12) (<= 1 d (days y m)))
    (shell-error "Invalid calendar date: ~a-~a-~a" y m d))
  (let ((t (gnc-time64-get-day-start (gnc-dmy2time64 d m y))))
    (unless (equal? (parts t) (list y m d)) (shell-error "Date outside the local calendar."))
    t))

(define (shift-month t n)
  (match (parts t)
    ((y m d)
     (let* ((i (+ (* y 12) m -1 n)) (year (floor-quotient i 12)) (month (1+ (modulo i 12))))
       (civil year month (min d (days year month)))))))

;; Start from local noon so a DST boundary does not shift the calendar day.
(define (shift-day t n)
  (gnc-time64-get-day-start (+ (gnc-time64-get-day-start t) 43200 (* n 86400))))

(define months '("january" "february" "march" "april" "may" "june"
                 "july" "august" "september" "october" "november" "december"))

(define (ordinal n)
  (if (<= 11 n 13) "th"
      (case (modulo n 10) ((1) "st") ((2) "nd") ((3) "rd") (else "th"))))

(define (resolve-day node today)
  (match node
    (('special "today") today)
    (('special "yesterday") (shift-day today -1))
    (('iso ('year y) ('two m) ('two d)) (civil (string->number y) (string->number m) (string->number d)))
    (('named-day . fields)
     (define (field key) (and=> (assq key fields) cadr))
     (let* ((d (string->number (field 'ordinal)))
            (name (field 'month))
            (index (list-index (lambda (m) (or (equal? m name)
                                               (equal? (string-take m 3) name))) months)))
       (unless index (shell-error "Unknown month: ~a" name))
       (when (and (field 'suffix) (not (equal? (field 'suffix) (ordinal d))))
         (shell-error "Invalid ordinal. Use ~a~a." d (ordinal d)))
       (when (and (field 'last) (field 'year)) (shell-error "Choose last or an explicit year."))
       (let ((m (1+ index)))
         (cond
          ((field 'year) (civil (string->number (field 'year)) m d))
          ((not (<= 1 d (days 2000 m))) (shell-error "Invalid day for ~a." name))
          (else
           (let loop ((y (car (parts today))))
             (when (< y 1400) (shell-error "No earlier date available."))
             (if (and (<= d (days y m))
                      ((if (field 'last) < <=) (civil y m d) today))
                 (civil y m d)
                 (loop (1- y)))))))))))

(define (bounds a b)
  (when (> a b) (shell-error "The start date is after the end date."))
  (cons (gnc-time64-get-day-start a) (gnc-time64-get-day-end b)))

(define month-counts '(("month" . 1) ("quarter" . 3) ("year" . 12)))

;; Offer the same comparison in help that the command will accept.
(define (period-unit p)
  (and p
       (let ((start (car p)) (end (1+ (cdr p))))
         (cond
          ((= (shift-day start 7) end) "week")
          ((= (caddr (parts start)) 1)
           (any (lambda (entry)
                  (and (= (shift-month start (cdr entry)) end) (car entry)))
                month-counts))
          (else #f)))))

(define (previous-period p unit)
  (unless (equal? (period-unit p) unit)
    (shell-error "Select a complete ~a first." unit))
  (cons (if (equal? unit "week") (shift-day (car p) -7)
            (shift-month (car p) (- (assoc-ref month-counts unit))))
        (1- (car p))))

(define* (shell-period spec #:optional (now (current-time)))
  (define today (gnc-time64-get-day-start now))
  (define (start unit)
    (match (parts today)
      ((y m d)
       (case unit
         ((week) (shift-day today (- (modulo (1- (tm:wday (gnc-localtime today))) 7))))
         ((month) (civil y m 1))
         ((quarter) (civil y (- m (modulo (1- m) 3)) 1))
         ((year) (civil y 1 1))))))
  (match spec
    (#f #f)
    (('today) (bounds today today))
    (('yesterday) (let ((t (shift-day today -1))) (bounds t t)))
    (('span a) (bounds (resolve-day a today) today))
    (('span a b) (bounds (resolve-day a today) (resolve-day b today)))
    (('this unit) (bounds (start unit) today))
    (('last n 'day) (bounds (shift-day today (- 1 n)) today))
    (('last n unit)
     (let ((t (start unit)))
       (cons (if (eq? unit 'week) (shift-day t (* -7 n))
                 (shift-month t (* n (case unit ((month) -1) ((quarter) -3) ((year) -12)))))
             (1- t))))))
