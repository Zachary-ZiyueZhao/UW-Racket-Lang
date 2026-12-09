#lang racket
(require "lambda-interp.rkt")
(provide debruijn-interp)

(define (shift exp amount depth)
  (match exp
    [(? exact-nonnegative-integer? index)
     (if (> index depth) (+ index amount) index)]
    [(DBvar _) exp]
    [(DBabs body) (make-DBabs (shift body amount (add1 depth)))]
    [(DBapp operator operand)
     (make-DBapp (shift operator amount depth) (shift operand amount depth))]))

(define (substitute body argument depth)
  (match body
    [(? exact-nonnegative-integer? index)
     (define target (add1 depth))
     (cond [(= index target) (shift argument depth 0)]
           [(> index target) (sub1 index)]
           [else index])]
    [(DBvar _) body]
    [(DBabs inner) (make-DBabs (substitute inner argument (add1 depth)))]
    [(DBapp operator operand)
     (make-DBapp (substitute operator argument depth)
                 (substitute operand argument depth))]))

(define (reduce-head exp)
  (match exp
    [(DBapp operator operand)
     (match (reduce-head operator)
       [(DBabs body) (reduce-head (substitute body operand 0))]
       [head (make-DBapp head operand)])]
    [_ exp]))

(define (debruijn-interp exp)
  (match (reduce-head exp)
    [(DBabs body) (make-DBabs (debruijn-interp body))]
    [(DBapp operator operand)
     (make-DBapp (debruijn-interp operator) (debruijn-interp operand))]
    [result result]))