#lang racket
(provide findx c x0)

(define c 4)
(define x0 2)

;; Proof:
;; Let c = 4 and x0 = 1.
;; For all integers x >= 1,
;; 2^x = 2 * 2^(x-1) <= 4 * 2^(x-1) = c*g(x).
;; Therefore f(x) is O(g(x)).
;;
;; To prove findx is correct:
;; We need 2^x > c * 2^(x-1).
;; Since 2^(x-1) > 0, this is equivalent to 2 > c.
;; If c < 2, x0 satisfies the inequality.
;; If c >= 2, no x can satisfy the inequality.
;; Hence findx is correct.

(define (findx c x0)
  (if (< c 2)
      x0
      'impossible))