#lang racket
(define-struct node (key left right))

(define (generate initial done? step final)
  (cond
    [(done? initial) (final initial)]
    [else
     (generate (step initial) done? step final)]))

(define (tree-size T)
  (cond
    [(empty? T) 0]
    [else (+ (tree-size (node-left T)) (tree-size (node-right T)) 1)]))

(define (count-matching T)
  (cond
    [(empty? T) 0]
    [else
     (+ (if (= (tree-size (node-left T))
               (tree-size (node-right T)))
            1
            0)
        (count-matching (node-left T))
        (count-matching (node-right T)))]))

(define (count-matching2 T)
  (generate
   (list (list T) empty 0)
   (lambda (s) (empty? (first s)))
   (lambda (s)
     (local
       [(define w (first s))
        (define sizes (second s))
        (define acc (third s))
        (define task (first w))
        (define r (rest w))]
       (cond
         [(empty? task)
          (list r (cons 0 sizes) acc)]
         [(symbol? task)
          (local
            [(define a (first sizes))
             (define b (second sizes))]
            (list
             r
             (cons (+ 1 a b)
                   (rest (rest sizes)))
             (if (= a b)
                 (add1 acc)
                 acc)))]
         [else
          (list
           (cons (node-left task)
                 (cons (node-right task)
                       (cons 'combine r)))
           sizes
           acc)])))
   third))

