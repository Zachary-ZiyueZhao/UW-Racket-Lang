#lang lazy
(require "IOStream.rkt")

;; The recursive call supplies the next element when the tail is requested.
(define (nats-from n)
  (cons n (nats-from (add1 n))))

(define Nats (nats-from 0))

(define (Kill k s)
  (filter (lambda (n) (not (zero? (remainder n k)))) s))

;; One GCD against the fixed product checks the odd primes through 43.
(define screen-primes '(3 5 7 11 13 17 19 23 29 31 37 41 43))
(define screen-bound 43)
(define screen-product (foldl * 1 screen-primes))

(define-struct candidate (n key))

;; Try the odd numbers in order and keep those coprime to the small product.
(define (screened-odds n)
  (let ([more (screened-odds (+ n 2))])
    (if (= (gcd n screen-product) 1)
        (cons (make-candidate n n) more)
        more)))

(define (odds-from n)
  (cons n (odds-from (+ n 2))))

;; The first number left in this stream is prime.
(define (base-sieve s)
  (let ([p (first s)])
    (cons p (base-sieve (Kill p (rest s))))))

(define larger-primes
  (filter (lambda (p) (> p screen-bound))
          (base-sieve (odds-from 3))))

(define-struct factor-table (limit product next))

;; A composite at most bound squared has a prime factor at most bound.
;; Each new table extends the product of primes above the screen bound.
(define (factor-tables bound s product)
  (let ([p (first s)])
    (if (> p bound)
        (make-factor-table (* bound bound)
                           product
                           (factor-tables (+ bound (max 8 (quotient bound 8)))
                                          s
                                          product))
        (factor-tables bound (rest s) (* product p)))))

(define tables (factor-tables screen-bound larger-primes 1))
(define batch-size 8)

(define (skip-candidates count s)
  (if (zero? count)
      s
      (skip-candidates (sub1 count) (rest s))))

(define (multiply-key c product)
  (* (candidate-key c) product))

;; Check several candidates with one GCD against the full table product.
;; If it finds any factors, check the individual keys against that GCD.
;; Width 2 makes the limit check include the larger member of a twin pair.
(define (batch-sieve s width table)
  (let ([limit (factor-table-limit table)])
    (if (> (+ (candidate-n (first s)) width) limit)
        (batch-sieve s width (factor-table-next table))
        (let* ([after-batch (skip-candidates batch-size s)]
               [fits? (<= (+ (candidate-n (first after-batch)) width) limit)]
               [batch (take (if fits? batch-size 1) s)]
               [tail (if fits? after-batch (rest s))]
               [common (gcd (foldl multiply-key 1 batch)
                            (factor-table-product table))]
               [survivors (if (= common 1)
                              batch
                              (filter (lambda (c) (= (gcd (candidate-key c) common) 1))
                                      batch))])
          (append survivors (batch-sieve tail width table))))))

;; Supply the small primes directly since the screen rejects their multiples.
(define primes
  (append (cons 2 screen-primes)
          (map candidate-n
               (batch-sieve (screened-odds (+ screen-bound 2)) 0 tables))))

(define twin-screen-product (quotient screen-product 3))

;; Try the even midpoints of odd pairs in order. For twins above 3,
;; the midpoint must be divisible by 3 or one of its neighbors will be.
;; The key mid^2 - 1 is the product of the two neighbors.
(define (screened-twins mid)
  (let ([more (screened-twins (+ mid 2))])
    (if (zero? (remainder mid 3))
        (let ([key (sub1 (* mid mid))])
          (if (= (gcd key twin-screen-product) 1)
              (cons (make-candidate (sub1 mid) key) more)
              more))
        more)))

(define (twin-pair c)
  (let ([n (candidate-n c)])
    (list n (+ n 2))))

;; Supply the pairs that contain a prime from the small screen.
(define twinprimes
  (append '((3 5) (5 7) (11 13) (17 19) (29 31) (41 43))
          (map twin-pair
               (batch-sieve (screened-twins (+ screen-bound 3)) 2 tables))))
