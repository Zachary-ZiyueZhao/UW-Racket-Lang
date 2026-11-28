#lang racket
(provide c x0 findx)

(define c 1)
(define x0 1)

;; Proof:
;; f(x) = x, g(x) = 2x
;; Let c = 1 and x0 = 1.
;; For all integers x >= 1, we have x <= 2x.
;; Therefore f(x) <= c*g(x).
;; Thus (findx 1 1) returns 'impossible.
;; Hence f(x) is O(g(x)).

(define (findx c x0)
  (if (> 1 (* 2 c))
      x0
      'impossible))
