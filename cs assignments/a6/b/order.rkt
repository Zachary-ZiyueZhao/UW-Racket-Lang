#lang racket
(provide c x0 findx)

(define c 100000000)
(define x0 1)

;; Proof:
;; For all integers x >= 1, we have 1 <= 98x.
;; Thus 2x + 1 <= 100x.
;; Since c = 100000000 and g(x) = x/1000000,
;; we have c*g(x) = 100x.
;; Hence f(x) <= c*g(x) for all x >= x0.
;; Therefore f(x) is O(g(x)).

(define (findx c x0)
  (if (> (+ (* 2 x0) 1) (/ (* c x0) 1000000))
      x0
      'impossible))