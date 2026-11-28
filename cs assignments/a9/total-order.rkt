#lang racket
(provide to? to< to<= to> to>= to= to!=
         to-min to-min-ident to-max to-max-ident
         to-op to-op-ident to-hide to-unhide)

(define to-min-ident 'above-all)
(define to-max-ident 'below-all)
(define (to-hide x) x)
(define (to-unhide x) x)
(define (to? x)
  (and (list? x) (= (length x) 2)
       (number? (first x)) (= (first x) (first x))
       (integer? (second x)) (>= (second x) 0)))

(define (to< a b)
  (cond
    [(or (equal? a to-min-ident) (equal? b to-max-ident)) false]
    [(or (equal? a to-max-ident) (equal? b to-min-ident)) true]
    [else
     (local [(define x (first a))
             (define y (first b))]
       (cond
         [(not (= (real-part x) (real-part y)))
          (< (real-part x) (real-part y))]
         [(not (= (imag-part x) (imag-part y)))
          (< (imag-part x) (imag-part y))]
         [else (< (second a) (second b))]))]))

(define (to> a b) (to< b a))
(define (to<= a b) (not (to> a b)))
(define (to>= a b) (not (to< a b)))
(define (to= a b) (and (to<= a b) (to>= a b)))
(define (to!= a b) (not (to= a b)))
(define (to-min a b) (if (to< a b) a b))
(define (to-max a b) (if (to< a b) b a))
(define to-op to-min)
(define to-op-ident to-min-ident)