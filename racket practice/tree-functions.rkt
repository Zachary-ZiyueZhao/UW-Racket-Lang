#lang racket
(provide tree-map tree-filter tree-foldl)

(define-struct node (key left right))

(define (tree-map f tree)
  (cond
    [(empty? tree) empty]
    [else
     (local
       [(define key (f (node-key tree)))
        (define left (tree-map f (node-left tree)))
        (define right (tree-map f (node-right tree)))]
       (make-node key left right))]))

(define (tree-filter pred tree)
  (local
    [(define (rebuild left right)
       (cond
         [(empty? left) right]
         [(empty? right) left]
         [else (make-node
                (node-key left)
                (node-left left)
                (rebuild (node-right left) right))]))]
    (cond
      [(empty? tree) empty]
      [else
       (local
         [(define key (node-key tree))
          (define left (tree-filter pred (node-left tree)))
          (define right (tree-filter pred (node-right tree)))]
         (if (pred key)
             (make-node key left right)
             (rebuild left right)))])))

(define (tree->in-order tree)
  (cond
    [(empty? tree) empty]
    [else
     (local
       [(define key (node-key tree))
        (define left (node-left tree))
        (define right (node-right tree))]
       (append (tree->in-order left) (cons key (tree->in-order right))))]))

(define (tree-foldl f base tree)
  (cond
    [(empty? tree) base]
    [else
     (local
       [(define key (node-key tree))
        (define left (node-left tree))
        (define right (node-right tree))]
       (tree-foldl f (f key (tree-foldl f base left)) right))]))