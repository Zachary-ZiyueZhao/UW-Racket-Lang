#lang racket
(require "scratchandwin.rkt")
(provide collect-prize)

(define (distinct-sorted? cards)
  (cond
    [(empty? (rest cards)) true]
    [(= (first cards) (first (rest cards))) false]
    [else (distinct-sorted? (rest cards))]))

(define (collect-prize cardlist)
    (cond
      [(and
        (list? cardlist)
        (not (empty? cardlist)))
       (local
         [(define n (length cardlist))
          (define results (map scratch cardlist))]
         (cond
           [(and
             (andmap (lambda (c) (not (equal? 'fraud c))) results)
             (andmap (lambda (c) (= n (first (rest c)))) results))
            (local
              [(define cards (sort (map first results) <))]
              (cond
                [(distinct-sorted? cards) 'prize]
                [else 'fraud]))]
           [else 'fraud]))]
      [else 'fraud]))