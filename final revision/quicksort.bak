#lang racket

(define (quicksort lst cmp)
  (cond
    [(or (empty? lst) (empty? (rest lst))) lst]
    [else
     (append
      (quicksort (filter (lambda (x) (cmp x (first lst))) (rest lst)) cmp)
      (cons (first lst) (quicksort (filter (lambda (x) (not (cmp x (first lst)))) (rest lst)) cmp)))]))

(quicksort '(1 3 2 5 4 7 6 8 9) <)
      