#lang racket

;; Definition of generate
(define (generate initial done? step final)
  (local
    [(define (gen initial)
      (cond 
        [(done? initial) (final initial)]
        [else  (gen (step initial))]))]
  (gen initial)))

;; foldr
(define (my-foldr f b lst)
  (generate
   (list (reverse lst) b)
   (lambda (x) (empty? (first x)))
   (lambda (x)
     (list
      (rest (first x))
      (f (first (first x)) (second x))))
   (lambda (x) (second x))))

(my-foldr + 1 '(0 1 2 3 4 5))

;; Binary tree by generate
(define-struct node (left right))

(define (countnode T)
  (generate
   (list (list T) 0)
   (lambda (x) (empty? (first x)))
   (lambda (x)
     (cond
       [(empty? (first (first x)))
        (list
         (rest (first x))
         (second x))]
       [else
        (list
         (cons (node-left (first (first x))) (cons (node-right (first (first x))) (rest (first x))))
         (add1 (second x)))]))
   second))

(countnode (make-node (make-node empty empty) (make-node empty empty)))

(define (height T)
  (generate
   (list (list T) empty)
   (lambda (s) (empty? (first s)))
   (lambda (s)
     (cond
       [(empty? (first (first s)))
        (list
         (rest (first s))
         (cons 0 (second s)))]
       [(symbol? (first (first s)))
        (list
         (rest (first s))
         (cons (add1 (max (first (second s)) (second (second s)))) (rest (rest (second s)))))]
       [else
        (list
         (cons (node-left (first (first s))) (cons (node-right (first (first s))) (cons 'calc (rest (first s)))))
         (second s))])) 
   (lambda (s) (first (second s)))))

(height (make-node (make-node (make-node empty (make-node empty empty)) (make-node empty (make-node empty empty))) (make-node empty empty)))
(height (make-node (make-node (make-node empty empty) empty) (make-node empty empty)))

(define (p? N)
  (generate
   (list #t 2)
   (lambda (s) (> (second s) (sqrt N)))
   (lambda (s)
     (cond
       [(zero? (remainder N (second s)))
        (list #f N)]
       [else
        (list (first s) (add1 (second s)))]))
   first))

(p? (* 28647341 28647343))

