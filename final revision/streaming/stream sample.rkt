#lang racket

;; This is not official streaming grammar! Don't use this in exams!
(define (from n)
  (cons n (lambda () (from (add1 n)))))

(define s (from 0))
(define s1 ((cdr s)))
(car s1)