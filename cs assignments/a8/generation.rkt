#lang racket
(require "generate.rkt")
(provide prime? my-build-list my-foldl my-insert my-insertion-sort)

(define (prime? n)
  (generate 2
    (lambda (x) (or (< x 2) (> (sqr x) n) (zero? (remainder n x))))
    (lambda (x) (add1 x))
    (lambda (x) (and (>= n 2) (> (sqr x) n)))))

(define (my-build-list n f)
  (generate (list (sub1 n) empty)
    (lambda (x) (< (first x) 0))
    (lambda (x) (list (sub1 (first x)) (cons (f (first x)) (second x))))
    (lambda (x) (second x))))

(define (my-foldl f z l)
  (generate (list l z)
    (lambda (x) (empty? (first x)))
    (lambda (x) (list (rest (first x)) (f (first (first x)) (second x))))
    (lambda (x) (second x))))

(define (my-insert e l <)
  (generate (list empty l)
    (lambda (x) (or (empty? (second x)) (not (< (first (second x)) e))))
    (lambda (x) (list (cons (first (second x)) (first x)) (rest (second x))))
    (lambda (x) (append (reverse (first x)) (cons e (second x))))))

(define (my-insertion-sort l <)
  (generate (list l empty)
    (lambda (x) (empty? (first x)))
    (lambda (x) (list (rest (first x)) (my-insert (first (first x)) (second x) <)))
    (lambda (x) (second x))))