
#lang racket
(provide c x0 findx)

(define c 10)
(define x0 100)

;; Proof:
;; f(x) = x
;; g(x) = 100 * floor(x/10)
;;
;; Part 1: Prove f(x) is O(g(x)).
;; Let c = 10 and x0 = 100.
;; For all integers x >= 100,
;; floor(x/10) > x/10 - 1.
;; Thus 1000 * floor(x/10) > 100x - 1000.
;; Since x >= 100, 100x - 1000 >= x.
;; Therefore f(x) <= c*g(x).
;; Hence f(x) is O(g(x)).
;;
;; Part 2: Prove findx is correct.
;; Let x = 10k + r, where 0 <= r <= 9.
;; Then floor(x/10) = k.
;; The required inequality is:
;;   10k + r > 100ck
;;   r > (100c - 10)k
;;
;; Case 1: c < 0.1.
;; Since 100c - 10 < 0 and k >= 0,
;; every positive integer x satisfies the inequality.
;; Therefore returning x0 is correct.
;;
;; Case 2: c >= 0.1.
;; Since 100c - 10 >= 0, the right-hand side
;; is nondecreasing as k increases.
;; The largest possible remainder is 9.
;; If no integer from x0 through 10k+9 works,
;; no integer in any later block can work either.
;; Thus returning 'impossible is correct.
;; The helper checks at most 10 integers.

(define (helper c x end)
  (cond
    [(> x end) 'impossible]
    [(> x (* 100 c (quotient x 10))) x]
    [else (helper c (+ x 1) end)]))

(define (findx c x0)
  (if (< c 1/10)
      x0
      (helper c x0 (+ (* 10 (quotient x0 10)) 9))))
