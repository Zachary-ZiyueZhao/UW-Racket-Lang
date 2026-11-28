#lang racket
(provide findx c x0)

(define c 'none)
(define x0 'none)

;; For any c > 0 and positive integer x0,
;; let x = max(x0, floor(c^2) + 1).
;; Then x >= x0 and x > c^2.
;; Since x > 0, sqrt(x) > c.
;; Multiplying both sides by sqrt(x),
;; we obtain x > c * sqrt(x).
;; Therefore findx always returns a valid integer.
;; No suitable pair (c, x0) exists.
;; Hence f(x) is not O(g(x)).

(define (findx c x0)
  (max x0 (+ (floor (* c c)) 1)))