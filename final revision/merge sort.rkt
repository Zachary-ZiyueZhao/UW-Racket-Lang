#lang racket
(define (merge-sort L)
  (local
    [(define (merge L1 L2)
       (cond
         [(empty? L1) L2]
         [(empty? L2) L1]
         [else
          (if (< (first L1) (first L2))
              (cons (first L1) (merge (rest L1) L2))
              (cons (first L2) (merge L1 (rest L2))))]))
     (define mid (quotient (length L) 2))]
    (cond
      [(or (empty? L) (empty? (rest L))) L]
      [else (merge (merge-sort (take L mid))
                   (merge-sort (drop L mid)))])))

