#lang racket

(provide avl-insert avl-delete avl-min avl-max)

;; Store entries as (cons integer-key element). Keys identify entries.
(struct node (entry left right height) #:transparent)

(define (height tree)
  (if (empty? tree) 0 (node-height tree)))

(define (make-node entry left right)
  (node entry left right (add1 (max (height left) (height right)))))

(define (balance-factor tree)
  (- (height (node-left tree)) (height (node-right tree))))

(define (rotate-right tree)
  (define left (node-left tree))
  (make-node (node-entry left) (node-left left)
             (make-node (node-entry tree) (node-right left) (node-right tree))))

(define (rotate-left tree)
  (define right (node-right tree))
  (make-node (node-entry right)
             (make-node (node-entry tree) (node-left tree) (node-left right))
             (node-right right)))

(define (rebalance entry left right)
  (define balance (- (height left) (height right)))
  (cond
    [(> balance 1)
     (rotate-right (make-node entry (if (negative? (balance-factor left))
                                       (rotate-left left) left) right))]
    [(< balance -1)
     (rotate-left (make-node entry left (if (positive? (balance-factor right))
                                            (rotate-right right) right)))]
    [else (make-node entry left right)]))

(define (avl-insert entry tree)
  (cond
    [(empty? tree) (make-node entry empty empty)]
    [else
     (define current (node-entry tree))
     (define left (node-left tree))
     (define right (node-right tree))
     (cond
       [(< (car entry) (car current)) (rebalance current (avl-insert entry left) right)]
       [(> (car entry) (car current)) (rebalance current left (avl-insert entry right))]
       [else tree])]))

(define (avl-delete entry tree)
  (cond
    [(empty? tree) empty]
    [else
     (define current (node-entry tree))
     (define left (node-left tree))
     (define right (node-right tree))
     (cond
       [(< (car entry) (car current)) (rebalance current (avl-delete entry left) right)]
       [(> (car entry) (car current)) (rebalance current left (avl-delete entry right))]
       [(empty? left) right]
       [(empty? right) left]
       [else
        (define successor (avl-min right))
        (rebalance successor left (avl-delete successor right))])]))

(define (avl-min tree)
  (cond
    [(empty? tree) (error 'avl-min "expected a nonempty AVL tree")]
    [(empty? (node-left tree)) (node-entry tree)]
    [else (avl-min (node-left tree))]))

(define (avl-max tree)
  (cond
    [(empty? tree) (error 'avl-max "expected a nonempty AVL tree")]
    [(empty? (node-right tree)) (node-entry tree)]
    [else (avl-max (node-right tree))]))
