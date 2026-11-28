#lang racket
(provide drawcard scratch)

(define-struct card (secret n))

(define (drawcard n)
  (make-card (add1 (random n)) n))

(define (scratch card)
  (cond
    [(card? card) (list (card-secret card) (card-n card))]
    [else 'fraud]))
