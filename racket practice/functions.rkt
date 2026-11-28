#lang racket
(provide listmap listfilter listfoldl listfoldr)

(define (listmap f lst)
  (cond
    [(empty? lst) empty]
    [else (cons (f (first lst)) (listmap f (rest lst)))]))

(define (listfilter f lst)
  (cond
    [(empty? lst) empty]
    [else
     (if (f (first lst))
         (cons (first lst) (listfilter f (rest lst)))
         (listfilter f (rest lst)))]))

(define (listfoldl f base lst)
  (cond
    [(empty? lst) base]
    [else (listfoldl f (f (first lst) base) (rest lst))]))

(define (listfoldr f base lst)
  (cond
    [(empty? lst) base]
    [else (f (first lst) (listfoldr f base (rest lst)))]))