#lang racket
(require "stream.rkt" "ordered-set.rkt" "total-order.rkt")
(provide count)

(define (find-record counts x)
  (local [(define candidate (os-after counts (list x 0)))]
    (if (and (to? candidate) (= x (first candidate))) candidate false)))

(define (count s)
  (stream-generate
   (list s os-empty)
   (lambda (state) (stream-empty? (first state)))
   (lambda (state)
     (local [(define remaining (first state))
             (define counts (second state))
             (define x (stream-first remaining))
             (define old (find-record counts x))
             (define updated
               (cond
                 [(not (= x x)) counts]
                 [old (os-union (os-difference counts (os-singleton old))
                                (os-singleton (list x (add1 (second old)))))]
                 [else (os-union counts (os-singleton (list x 1)))]))]
       (list (stream-rest remaining) updated)))
   (lambda (state)
     (local [(define x (stream-first (first state)))
             (define old (find-record (second state) x))]
       (list x (if old (second old) 0))))))