;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A3c) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right))
(define tree-0 (make-node (make-node empty (make-node empty empty)) empty))
(define tree-1 (make-node (make-node empty empty) (make-node empty empty)))

(define (nd n x)
  (cond
    [(equal? x 'left) (if (empty? n) 1 (node-left n))]
    [else (if (empty? n) 1 (node-right n))]))

(define (thh t h)
  (if (equal? t 1) 1
  (+ h (add1 (max (thh (nd t 'left) h) (thh (nd t 'right) h))))))

;; Examples
(check-expect (tree-height empty) 0)   ; base case
(check-expect (tree-height tree-0) 3)  ; normal recursive case

(define (tree-height t)
  (if (empty? t) 0
  (- (thh t 0) 2)))

;; Test
(check-expect
 (tree-height (make-node empty empty))
 1)
(check-expect (tree-height tree-1) 2)
(check-expect (tree-height (make-node empty (make-node empty empty))) 2)
(check-expect (tree-height (make-node empty tree-0)) 4)

(define (tchelper2 n m)
  (cond
    [(= n m) empty]
    [else (make-node empty (tchelper2 n (add1 m)))]))

;; Examples
(check-expect (tree-create-max 0) empty)
(check-expect
 (tree-create-max 4)
 (make-node
  empty
  (make-node
   empty
   (make-node
    empty
    (make-node empty empty)))))
    
(define (tree-create-max n) (tchelper2 n 0))

;; Test
(check-expect
 (tree-create-max 1)
 (make-node empty empty))
(check-expect (tree-create-max 2) (make-node empty (make-node empty empty)))
(check-expect (tree-create-max 3)
              (make-node empty (make-node empty (make-node empty empty))))
(check-expect (tree-height (tree-create-max 5)) 5)

(define (tcmhelper left)
  (cond
    [(= left 0) empty]
    [else (make-node (tcmhelper (quotient (sub1 left) 2)) (tcmhelper (- (sub1 left) (quotient (sub1 left) 2))))]))

;; Examples
(check-expect (tree-create-min 0) empty)

(check-expect
 (tree-create-min 4)
 (make-node
  (make-node empty empty)
  (make-node empty
             (make-node empty empty))))

(define (tree-create-min n) (tcmhelper n))

;; Test
(check-expect
 (tree-create-min 1)
 (make-node empty empty))
(check-expect (tree-create-min 2) (make-node empty (make-node empty empty)))
(check-expect (tree-create-min 3)
              (make-node (make-node empty empty) (make-node empty empty)))
(check-expect (tree-height (tree-create-min 7)) 3)

;; Examples
(check-expect (tree-count-max 0) 1)
(check-expect (tree-count-max 4) 8)

(define (tree-count-max n)
  (cond
    [(< n 0) 0]
    [(= n 0) 1]
    [else (expt 2 (sub1 n))]))

;; Test
(check-expect (tree-count-max -1) 0)
(check-expect (tree-count-max 1) 1)
(check-expect (tree-count-max 2) 2)
(check-expect (tree-count-max 3) 4)

;; Examples
(check-expect (tree-count-min 0) 1)
(check-expect (tree-count-min 8) 94)

(define (tree-count-min n)
  (cond
    [(< n 0) 0]
    [else (A n (H n 1) 0 -1)]))

;; Test
(check-expect (tree-count-min -1) 0)

(define (H n m)
  (cond
    [(<= n 0) 0]
    [(= n 1) m]
    [else
     (H (quotient n 2) (add1 m))]))

(define (A n h sum i)
  (cond
    [(< n 0) 0]
    [(= n 0) 1]
    [(< h 1) 0]
    [(= i (sub1 n)) sum]
    [else
     (A n h (+ sum (B n (add1 i) (sub1 h))) (add1 i))]))

(define (B n i h)
  (* (A i h 0 -1)
     (A (- (sub1 n) i) h 0 -1)))

(check-expect (tree-count-min -1) 0)
(check-expect (tree-count-min 0) 1)
(check-expect (tree-count-min 1) 1)
(check-expect (tree-count-min 2) 2)
(check-expect (tree-count-min 3) 1)
(check-expect (tree-count-min 4) 6)
(check-expect (tree-count-min 5) 6)
(check-expect (tree-count-min 6) 4)
(check-expect (tree-count-min 7) 1)
(check-expect (tree-count-min 8) 94)
