;;Leaderboard ludoymi&mjczy
#lang lazy
(require "IOStream.rkt")

;; Generate the natural numbers starting at 0.
(define Nats (cons 0 (map add1 Nats)))

;; Remove multiples of k from the stream s.
(define (Kill k s)
  (filter (lambda (x) (not (zero? (remainder x k)))) s))

;; 30030 is the product of all primes up to 16.
(define initial-bound 16)
(define initial-product 30030)

;; Use the old product to find new primes in this range.
;; Multiply each new prime into acc.
(define (extend-product x hi old acc)
  (cond [(> x hi) acc]
        [(= (gcd x old) 1)
         (extend-product (+ x 2) hi old (* acc x))]
        [else
         (extend-product (+ x 2) hi old acc)]))

;; Double the bound and add the new prime factors to the product.
(define (grow-product bound product)
  (extend-product (add1 bound) (* 2 bound) product product))

;; Check one number at a time. If it is above the limit,
;; grow the product and check the same number again.
(define (prime-scan-primorial x bound limit product)
  (cond
    [(> x limit)
     (prime-scan-primorial x (* 2 bound) (* 4 limit)
                           (grow-product bound product))]
    [(= (gcd x product) 1)
     (cons x (prime-scan-primorial (+ x 1) bound limit product))]
    [else
     (prime-scan-primorial (+ x 1) bound limit product)]))

;; Start with the first six primes, then check numbers from 17 onward.
(define primes
  (append '(2 3 5 7 11 13)
          (prime-scan-primorial 17 initial-bound 256 initial-product)))

;; Reuse the same candidate positions in each block of 30030 numbers.
(define wheel-period 30030)
(define wheel-factor (quotient wheel-period 6))

;; Start at 5 and step by 6.
;; Skip a pair if either number is divisible by 5, 7, 11, or 13.
(define twin-offsets
  (filter
   (lambda (r)
     (= (gcd (* r (+ r 2)) wheel-factor) 1))
   (build-list wheel-factor
               (lambda (i) (+ 5 (* 6 i))))))

;; Check the next candidate in this block.
;; When the block is empty, move on to the next block.
(define (twin-candidate base offsets bound limit product)
  (cond
    [(empty? offsets)
     (twin-candidate (+ base wheel-period)
                     twin-offsets
                     bound limit product)]
    [else
     (twin-test (+ base (first offsets))
                base offsets bound limit product)]))

;; If x+2 is above the limit, grow the product and try again.
;; Use one GCD to check both numbers for small prime factors.
;; If both numbers are prime, add the pair to the stream.
(define (twin-test x base offsets bound limit product)
  (cond
    [(> (+ x 2) limit)
     (twin-test x base offsets
                (* 2 bound)
                (* 4 limit)
                (grow-product bound product))]

    [(= (gcd (* x (+ x 2)) product) 1)
     (cons
      (list x (+ x 2))
      (twin-candidate base (rest offsets)
                      bound limit product))]

    [else
     (twin-candidate base (rest offsets)
                     bound limit product)]))

;; Add the first three pairs by hand because the wheel skips them.
;; Then look for the remaining pairs starting at 17.
(define twinprimes
  (append
   '((3 5) (5 7) (11 13))
   (twin-candidate
    0
    (filter (lambda (r) (>= r 17)) twin-offsets)
    initial-bound
    256
    initial-product)))