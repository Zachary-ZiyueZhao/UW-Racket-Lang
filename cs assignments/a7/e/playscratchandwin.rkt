#lang racket
(provide playgame)
(require "scratchandwin.rkt")
(require "avl-cs145.rkt")

(define (game-helper n cards set count)
  (cond
    [(= n count) cards]
    [else
     (local
       [(define newcard (drawcard n))
        (define secret (first (scratch newcard)))
        (define newset (insertavl set secret))]
       (if (= (sizeavl newset) (sizeavl set))
           (game-helper n cards set count)
           (game-helper n (cons newcard cards) newset (add1 count))))]))

(define (playgame n)
  (game-helper n empty empty 0))