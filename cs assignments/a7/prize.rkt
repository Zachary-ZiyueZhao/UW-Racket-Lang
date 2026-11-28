#lang racket
(require "scratchandwin.rkt")
(provide collect-prize)

(define (collect-prize cardlist)
  (cond
    [(and
      (list? cardlist)
      (not (empty? cardlist))
      (andmap (lambda (c) (not (equal? 'fraud (scratch c)))) cardlist)
      (andmap (lambda (c) (= (length cardlist) (first (rest (scratch c))))) cardlist)
      (andmap (lambda (x) (= 1 (length (filter (lambda (y) (= x y)) (map first (map scratch cardlist)))))) (map first (map scratch cardlist))))
     'prize]
    [else 'fraud]))