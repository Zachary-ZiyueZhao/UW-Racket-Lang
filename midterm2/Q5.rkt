#lang racket
(foldl (lambda (x acc) (+ x acc)) 0 '(1 2 3 4 5 6))

(define (compose lof v)
  (foldr (lambda (f x) (f x)) v lof))
(compose (list add1 sqr sub1) 3)

(define (fff p L)
  (foldr (lambda (x acc) (if (p x) (cons x acc) acc)) empty L))
(fff even? '(1 2 3 4 5 6 7 8 9 0))

(define (list-min L)
  (foldl min (first L) L))
(list-min '(5 2 6 98 4 2 5 7 1 4 7))