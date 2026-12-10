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

;; reverse
(define (my-reverse lst)
  (generate
   (list lst empty)
   (lambda (s) (empty? (first s)))
   (lambda (s)
     (list
      (rest (first s))
      (cons (first (first s)) (second s))))
   second))

(my-reverse '(0 1 2 3 4 5 6 7 8 9))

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

;; check prime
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

(p? 59)
(p? 51)

;; Practice

;; step tracing
(generate (list 1 0)
          (lambda (s) (> (first s) 7))
          (lambda (s)
            (list (+ 2 (first s))
                  (+ (second s) (first s))))
          second)

;; 1. done? : (lambda (s) (> 1 7)) -> false, state = '(3 1)
;; 2. done? : (lambda (s) (> 3 7)) -> false, state = '(5 4)
;; 3. done? : (lambda (s) (> 5 7)) -> false, state = '(7 9)
;; 4. done? : (lambda (s) (> 7 7)) -> false, state = '(9 16)
;; 5. done? : (lambda (s) (> 9 7)) -> true, output = 16
;; if change > to >=, step will only run 3 times, output = 9

;; sum-prefix : (listof Int) -> Int
(define (sum-prefix xs)
  (local [(define (go remaining total)
            (cond
              [(empty? remaining) total]
              [(negative? (first remaining)) total]
              [else (go (rest remaining)
                        (+ total (first remaining)))]))]
    (go xs 0)))

;; change it into generate version
(define (sum-prefix-generation xs)
  (generate
   (list xs 0)
   (lambda (s) (or (empty? (first s)) (negative? (first (first s)))))
   (lambda (s)
     (list
      (rest (first s))
      (+ (first (first s)) (second s))))
   second))

(sum-prefix '(1 2 3 4 5))
(sum-prefix-generation '(1 2 3 4 5))

;; find longest increasing sublist
(define (longest-rise lst)
  (generate
   (if (empty? lst)
       (empty 0 empty 0)
       (list (rest lst) 1 (first lst) 1)) ;; state: (pending list, current length of rising sublist, last element, max length)
   (lambda (s) (empty? (first s)))
   (lambda (s)
     (cond
       [(> (first (first s)) (third s))
        (list
         (rest (first s))
         (add1 (second s))
         (first (first s))
         (max (add1 (second s)) (fourth s)))]
       [else
        (list
         (rest (first s))
         1
         (first (first s))
         (max 1 (fourth s)))]))
   (lambda (s) (fourth s))))

(longest-rise (list 2 2 2 3 4 0 1 4 5 2))

;; Sorting

;; Merge two lists together
(define (merge lst1 lst2 cmp)
  (generate
   (list lst1 lst2 empty)
   (lambda (s) (or (empty? (first s)) (empty? (second s))))
   (lambda (s)
     (cond
       [(cmp (first (first s)) (first (second s)))
        (list
         (rest (first s))
         (second s)
         (cons (first (first s)) (third s)))]
       [else
        (list
         (first s)
         (rest (second s))
         (cons (first (second s)) (third s)))]))
   (lambda (s)
     (if (empty? (first s))
         (append (reverse (third s)) (second s))
         (append (reverse (third s)) (first s))))))

(merge '(1 3 5) '(2 4 6 8 10 11) <)

;; To merge pairs of lists
(define (stepmerge lst cmp)
  (generate
   (list empty lst)
   (lambda (s) (or (empty? (second s)) (empty? (rest (second s)))))
   (lambda (s)
     (list
      (cons (merge (first (second s)) (second (second s)) cmp) (first s))
      (rest (rest (second s)))))
   (lambda (s) (append (first s) (second s)))))

(stepmerge (list '(1 2) '(2 4) '(7 9) '(2 6) '(3 7)) <)

;; To divide a list into numbers and then apply merge sort
(define (mergesort lst cmp)
  (generate
   (map list lst)
   (lambda (s) (or (empty? s) (empty? (rest s))))
   (lambda (s) (stepmerge s cmp))
   (lambda (s) (if (empty? s) empty (first s)))))

(mergesort (list 1 5 2 6 2 7 8 3 2 6 8) <)