#lang racket
(define-struct node (key left right size))

(define (bst-insert k T)
  (cond
    [(empty? T) (make-node k empty empty 1)]
    [else
     (if (> k (node-key T))
         (make-node (node-key T)
                    (node-left T)
                    (bst-insert k (node-right T))
                    (add1 (node-size T)))
         (make-node (node-key T)
                    (bst-insert k (node-left T))
                    (node-right T)
                    (add1 (node-size T))))]))

(define (kth-smallest k T)
  (local [(define left (node-left T))
          (define rank (if (empty? left) 1 (add1 (node-size left))))]
    (cond
      [(= k rank) (node-key T)]
      [(< k rank) (kth-smallest k left)]
      [else (kth-smallest (- k rank) (node-right T))])))