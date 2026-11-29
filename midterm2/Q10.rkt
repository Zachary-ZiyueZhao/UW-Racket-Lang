#lang racket
(define (my-build-list n f)
  (local
    [(define (my-build-list-helper n f idx)
       (if (= n idx) empty (cons (f idx) (my-build-list-helper n f (add1 idx)))))]
    (my-build-list-helper n f 0)))
(my-build-list 4 sqr)