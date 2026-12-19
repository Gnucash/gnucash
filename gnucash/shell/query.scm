;; SPDX-License-Identifier: GPL-2.0-or-later
(define-module (gnucash shell query)
  #:use-module (gnucash engine)
  #:use-module (gnucash app-utils)
  #:use-module (gnucash shell business)
  #:use-module (gnucash shell dates)
  #:use-module (srfi srfi-1)
  #:export (account-path account-row split-row transaction-row related-accounts account-activity recent-transactions matches))
(define (account-path a)
  (let loop ((a a) (names '()))
    (if (or (null? a) (= (xaccAccountGetType a) ACCT-TYPE-ROOT))
        (string-join names ":")
        (loop (gnc-account-get-parent a) (cons (clean (xaccAccountGetName a)) names)))))
(define (account-row a) (row 'account a (account-path a)))
(define (split-row s)
  (let* ((a (xaccSplitGetAccount s)) (tx (xaccSplitGetParent s)) (t (xaccTransGetDate tx)))
    (row 'split s (format #f "~a  ~a  ~a  Amount ~a  Value ~a"
                         (shell-date t) (clean (xaccTransGetDescription tx)) (account-path a)
                         (money (xaccAccountGetCommodity a) (xaccSplitGetAmount s))
                         (money (xaccTransGetCurrency tx) (xaccSplitGetValue s))) t)))

;; Add only amounts in the selected branch. Never add different commodities.
(define (amounts splits)
  (define totals (make-hash-table))
  (for-each
   (lambda (s)
     (let* ((c (xaccAccountGetCommodity (xaccSplitGetAccount s)))
            (key (gnc-commodity-get-unique-name c))
            (prior (hash-ref totals key)))
       (hash-set! totals key (cons c (+ (if prior (cdr prior) 0) (xaccSplitGetAmount s))))))
   splits)
  (string-join (sort (hash-map->list (lambda (_ pair) (money (car pair) (cdr pair))) totals)
                     string<?) ", "))

(define (transaction-row ss)
  (let* ((tx (xaccSplitGetParent (car ss))) (date (xaccTransGetDate tx)))
    (row 'transaction tx (format #f "~a  ~a  ~a" (shell-date date)
                                 (clean (xaccTransGetDescription tx)) (amounts ss)) date)))

(define (transaction-newer? a b) (positive? (xaccTransOrder a b)))

(define (accounts-in-scope a branch?)
  (if branch? (cons a (gnc-account-get-descendants-sorted a)) (list a)))

;; Each candidate holds the transaction and its in-scope splits. Use the
;; same strict order for admission and sorting, including same-day ties.
(define (recent-transactions a limit branch?)
  (define top '())
  (define (consider s)
    (let* ((tx (xaccSplitGetParent s))
           (order (and (= (length top) limit) (xaccTransOrder tx (car (last top))))))
      (unless (and order (negative? order))
        (let ((known (find (lambda (entry) (zero? (xaccTransOrder tx (car entry)))) top)))
          (if known
              (set-cdr! known (cons s (cdr known)))
              (begin
                (set! top (sort (cons (list tx s) top)
                                (lambda (a b) (transaction-newer? (car a) (car b)))))
                (when order (set! top (take top limit)))))))))
  (for-each (lambda (account) (for-each consider (xaccAccountGetSplitList account)))
            (accounts-in-scope a branch?))
  (map (compose transaction-row cdr) top))

(define (account-activity a p needle mode branch?)
  (define (parent ss) (xaccSplitGetParent (car ss)))
  (define groups (make-hash-table))
  (define splits
    (filter (lambda (s)
              (let ((tx (xaccSplitGetParent s)))
                (and (within? (xaccTransGetDate tx) p)
                     (or (not needle) (string-contains-ci (clean (xaccTransGetDescription tx)) needle)))))
            (append-map xaccAccountGetSplitList (accounts-in-scope a branch?))))
  (if (eq? mode 'splits)
      (map split-row (sort splits split-newer?))
      (begin
        (for-each (lambda (s)
                    (let ((id (gncTransGetGUID (xaccSplitGetParent s))))
                      (hash-set! groups id (cons s (hash-ref groups id '()))))) splits)
        (case mode
          ((summary)
           (say "~a transactions  Net change  ~a" (hash-count (const #t) groups)
                (if (null? splits) "No activity" (amounts splits)))
           '())
          (else
           (map transaction-row
                (sort (hash-map->list (lambda (_ ss) ss) groups)
                      (lambda (x y) (transaction-newer? (parent x) (parent y))))))))))

(define (matches items key names)
  (define (select test)
    (filter (lambda (item) (any (lambda (s) (test (clean s) key)) (names item))) items))
  (let ((exact (select string-ci=?)))
    (if (pair? exact) exact (select string-contains-ci))))

;; Use transaction values for sign comparisons across commodities. Only
;; direct postings establish an origin, even in a branch-wide preview.
(define (related-accounts tx origin payment?)
  (define splits (xaccTransGetSplitList tx))
  (define (same? a b) (equal? (gncAccountGetGUID a) (gncAccountGetGUID b)))
  (define (from? s) (same? origin (xaccSplitGetAccount s)))
  (define source (filter from? splits))
  (define net (apply + (map xaccSplitGetValue source)))
  (define (candidate? s)
    (let ((type (xaccAccountGetType (xaccSplitGetAccount s))))
      (and (not (from? s))
           (or (not payment?)
               (and (memv type (list ACCT-TYPE-BANK ACCT-TYPE-CASH ACCT-TYPE-CREDIT))
                    (negative? (* net (xaccSplitGetValue s))))))))
  (when (null? source)
    (shell-error "The original account has no direct split. Choose a split first."))
  (when (and payment? (or (zero? net) (xaccTransGetVoidStatus tx) (not (xaccTransIsBalanced tx))))
    (shell-error "Cannot establish a payment direction."))
  (map account-row
       (sort (delete-duplicates (map xaccSplitGetAccount (filter candidate? splits)) same?)
             (lambda (a b) (negative? (xaccAccountOrder a b))))))
