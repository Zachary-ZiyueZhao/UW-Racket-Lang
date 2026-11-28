#lang racket
(provide playgame)
(require "scratchandwin.rkt")

(define (game-helper n cards)
  (cond
    [(= n (length cards)) cards]
    [else
     (local
       [(define newcard (drawcard n))]
       (if (member (first (scratch newcard)) (map (lambda (x) (first (scratch x))) cards))
           (game-helper n cards)
           (game-helper n (cons newcard cards))))]))

(define (playgame n)
  (game-helper n empty))
