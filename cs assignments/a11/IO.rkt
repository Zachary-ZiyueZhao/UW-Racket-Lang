;;Leaderboard ludoymi&mjczy
#lang lazy
(require "IOStream.rkt")

(define Nats (cons 0 (map add1 Nats)))

(define (Kill k s)
  (filter (lambda (x) (not (zero? (remainder x k)))) s))

(define initial-bound 16)
(define initial-product 30030)

(define (extend-product x hi old acc)
  (cond [(> x hi) acc]
        [(= (gcd x old) 1)
         (extend-product (+ x 2) hi old (* acc x))]
        [else (extend-product (+ x 2) hi old acc)]))

(define (grow-product bound product)
  (extend-product (add1 bound) (* 2 bound) product product))

(define (prime-scan x gap bound limit product)
  (cond
    [(> x limit)
     (prime-scan x gap (* 2 bound) (* 4 limit)
                 (grow-product bound product))]
    [(= (gcd x product) 1)
     (cons x (prime-scan (+ x gap) (- 6 gap) bound limit product))]
    [else (prime-scan (+ x gap) (- 6 gap) bound limit product)]))

(define primes
  (append '(2 3 5 7 11 13)
          (prime-scan 17 2 initial-bound 256 initial-product)))

(define wheel-period 9699690)
(define wheel-factor (quotient wheel-period 6))

(define twin-offsets
  (filter
   (lambda (r)
     (= (gcd (* r (+ r 2)) wheel-factor) 1))
   (build-list wheel-factor
               (lambda (i) (+ 5 (* 6 i))))))

(define (twin-candidate base offsets bound limit product)
  (cond
    [(empty? offsets)
     (twin-candidate (+ base wheel-period)
                     twin-offsets
                     bound limit product)]
    [else
     (twin-test (+ base (first offsets))
                base offsets bound limit product)]))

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

(define twinprimes
  (append
   '((3 5) (5 7) (11 13) (17 19))
   (twin-candidate
    0
    (filter (lambda (r) (>= r 23)) twin-offsets)
    initial-bound
    256
    initial-product)))
