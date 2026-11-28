#lang racket
(provide to? to< to<= to> to>= to= to!=
         to-min to-min-ident to-max to-max-ident
         to-op to-op-ident to-hide to-unhide)

(define to-min-ident 'above-all)
(define to-max-ident 'below-all)
(define (to-hide x) x)
(define (to-unhide x) x)

(define (to? x)
  (and (list? x) (= (length x) 3)
       (or (equal? (first x) 'player) (equal? (first x) 'rank))
       (string? (second x)) (real? (third x))))

(define (player<? a b)
  (cond
    [(string<? (second a) (second b)) true]
    [(string<? (second b) (second a)) false]
    [else (and (empty? (rest (rest a))) (not (empty? (rest (rest b)))))]))

(define (rank<? a b)
  (cond
    [(> (third a) (third b)) true]
    [(< (third a) (third b)) false]
    [(string-ci<? (second a) (second b)) true]
    [(string-ci<? (second b) (second a)) false]
    [else (string<? (second a) (second b))]))

(define (to< a b)
  (cond
    [(or (equal? a to-min-ident) (equal? b to-max-ident)) false]
    [(or (equal? a to-max-ident) (equal? b to-min-ident)) true]
    [(not (equal? (first a) (first b))) (equal? (first a) 'player)]
    [(equal? (first a) 'player) (player<? a b)]
    [else (rank<? a b)]))

(define (to> a b) (to< b a))
(define (to<= a b) (not (to> a b)))
(define (to>= a b) (not (to< a b)))
(define (to= a b) (and (to<= a b) (to>= a b)))
(define (to!= a b) (not (to= a b)))
(define (to-min a b) (if (to< a b) a b))
(define (to-max a b) (if (to< a b) b a))
(define to-op to-min)
(define to-op-ident to-min-ident)