#lang racket
(require "lambda-interp.rkt")
(provide lambda->debruijn)

(define (lambda->debruijn exp)
  (define (convert exp scope)
    (match exp
      [(Var id)
       (let find ([names scope] [index 1])
         (cond
           [(empty? names) (make-DBvar id)]
           [(symbol=? id (first names)) index]
           [else (find (rest names) (add1 index))]))]
      [(Abs parameter body)
       (make-DBabs (convert body (cons parameter scope)))]
      [(App operator operand)
       (make-DBapp (convert operator scope) (convert operand scope))]))
  (convert exp '()))