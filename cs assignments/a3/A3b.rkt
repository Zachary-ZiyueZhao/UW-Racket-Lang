;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A3b) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right))

(define (xor a b)
  (or (and a (not b))
      (and (not a) b)))

(define (tshelper t1 t2 val)
  (if val
      (cond
        [(and (empty? t1) (empty? t2)) true]
        [(xor (empty? t1) (empty? t2)) false]
        [else (and (tshelper (node-left t1) (node-left t2) true)
                   (tshelper (node-right t1) (node-right t2) true))])
      false))

(check-expect (tree-similar? (make-node empty empty) empty) false)
(check-expect
 (tree-similar? (make-node empty (make-node empty empty))
                (make-node (make-node empty empty) empty))
 false)

(define (tree-similar? t1 t2) (tshelper t1 t2 true))

;; test samples
(check-expect (tree-similar? empty empty) true)
(check-expect
 (tree-similar? (make-node empty empty)
                (make-node empty empty))
 true)
(check-expect
 (tree-similar? empty
                (make-node empty empty))
 false)
(check-expect
 (tree-similar?
  (make-node empty empty)
  (make-node (make-node empty empty) empty))
 false)
(check-expect
 (tree-similar?
  (make-node
   (make-node empty (make-node empty empty))
   empty)
  (make-node
   (make-node empty (make-node empty empty))
   empty))
 true)

(define (tchelper1 n m)
  (cond
    [(= n m) empty]
    [else (make-node (tchelper1 n (add1 m)) empty)]))
    
(check-expect (tree-create 0) empty)
(check-expect (tree-create 4)
              (make-node (make-node (make-node (make-node empty empty) empty) empty) empty))

(define (tree-create n) (tchelper1 n 0))

;; test samples
(check-expect (tree-create 0) empty)
(check-expect (tree-create 1) (make-node empty empty))
(check-expect (tree-create 2) (make-node (make-node empty empty) empty))
(check-expect (tree-create 3) (make-node (make-node (make-node empty empty) empty) empty))

(define (tchelper2 n m)
  (cond
    [(= n m) empty]
    [else (make-node empty (tchelper2 n (add1 m)))]))
    
(check-expect (tree-create-c 0) empty)
(check-expect (tree-create-c 4)
              (make-node empty (make-node empty (make-node empty (make-node empty empty)))))

(define (tree-create-c n) (tchelper2 n 0))

;; test samples
(check-expect (tree-create-c 0) empty)
(check-expect (tree-create-c 1) (make-node empty empty))
(check-expect (tree-create-c 2) (make-node empty (make-node empty empty)))
(check-expect (tree-create-c 3) (make-node empty (make-node empty (make-node empty empty))))

(check-expect (tree-create-d 0) empty)
(check-expect (tree-create-d 4)
              (make-node empty (make-node (make-node (make-node empty empty) empty) empty)))

(define (tree-create-d n)
  (cond
    [(= n 0) empty]
    [else (make-node empty (tchelper1 n 1))]))

;; test samples
(check-expect (tree-create-d 0) empty)
(check-expect (tree-create-d 1) (make-node empty empty))
(check-expect (tree-create-d 2) (make-node empty (make-node empty empty)))
(check-expect (tree-create-d 3) (make-node empty (make-node (make-node empty empty) empty)))

;; check similar
(check-expect
 (tree-similar? (tree-create 3)
                (tree-create-c 3))
 false)
(check-expect
 (tree-similar? (tree-create 3)
                (tree-create-d 3))
 false)
(check-expect
 (tree-similar? (tree-create-c 3)
                (tree-create-d 3))
 false)

(define (f n i sum)
  (cond
    [(< n 0) 0]
    [(< n 2) 1]
    [else
     (cond
        [(= i (sub1 n)) (+ sum (g n i))]
        [else (f n (add1 i) (+ sum (g n i)))])]))

(define (g n x)
  (* (f x 0 0) (f (- (sub1 n) x) 0 0)))

(check-expect (tree-count -2) 0)
(check-expect (tree-count 6) 132)

(define (tree-count n)
  (f n 0 0))

;; test samples
(check-expect (tree-count -1) 0)
(check-expect (tree-count 0) 1)
(check-expect (tree-count 1) 1)
(check-expect (tree-count 2) 2)
(check-expect (tree-count 3) 5)
(check-expect (tree-count 4) 14)
(check-expect (tree-count 5) 42)
