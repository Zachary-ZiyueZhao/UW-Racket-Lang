#lang racket
(provide to? to< to<= to> to>= to= to!=
         to-min to-min-ident to-max to-max-ident
         to-op to-op-ident to-hide to-unhide)

(define to-min-ident 'above-all)
(define to-max-ident 'below-all)
(define (to-hide x) x)
(define (to-unhide x) x)
(define (to? x)
  (and (list? x) (= (length x) 2) (string? (first x)) (real? (second x))))

(define (to< a b)
  (cond
    [(or (equal? a to-min-ident) (equal? b to-max-ident)) false]
    [(or (equal? a to-max-ident) (equal? b to-min-ident)) true]
    [(string<? (first a) (first b)) true]
    [(string<? (first b) (first a)) false]
    [else (and (empty? (rest a)) (not (empty? (rest b))))]))

(define (to> a b) (to< b a))
(define (to<= a b) (not (to> a b)))
(define (to>= a b) (not (to< a b)))
(define (to= a b) (and (to<= a b) (to>= a b)))
(define (to!= a b) (not (to= a b)))
(define (to-min a b) (if (to< a b) a b))
(define (to-max a b) (if (to< a b) b a))

(define to-op-ident false)
(define (to-op a b)
  (cond
    [(not a) b]
    [(not b) a]
    [(> (second a) (second b)) a]
    [(< (second a) (second b)) b]
    [(string-ci<? (first a) (first b)) a]
    [(string-ci<? (first b) (first a)) b]
    [(string<? (first a) (first b)) a]
    [else b]))