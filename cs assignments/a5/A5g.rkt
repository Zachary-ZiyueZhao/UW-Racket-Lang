;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;;  * empty, or
;;  * (make-node BST BST Int) such that:
;;       - all keys in left are less than key
;;       - all keys in right are greater than key
;;       - left and right are both BSTs

(define-struct result (tree rest))
;; A Result is a (make-result BST (listof Int)).

;; rand->balanced: (listof Int) -> BST
(check-expect (rand->balanced empty) empty)
(check-expect (rand->balanced (list 3 1 2))
              (make-node (make-node empty empty 1)
                         (make-node empty empty 3)
                         2))

(define (rand->balanced lst)
  (list->balanced (bst->list (rand->bst lst))))


;; rand->bst: (listof Int) -> BST
(check-expect (rand->bst empty) empty)
(check-expect (rand->bst (list 3 1 5))
              (make-node (make-node empty empty 1)
                         (make-node empty empty 5)
                         3))

(define (rand->bst lst)
  (cond
    [(empty? lst) empty]
    [else (insert-all (rest lst)
                      (make-node empty empty (first lst)))]))


;; insert-all: (listof Int) BST -> BST
(check-expect (insert-all empty empty) empty)
(check-expect (insert-all (list 1 3)
                          (make-node empty empty 2))
              (make-node (make-node empty empty 1)
                         (make-node empty empty 3)
                         2))

(define (insert-all lst t)
  (cond
    [(empty? lst) t]
    [else (insert-all (rest lst)
                      (bst-insert (first lst) t))]))


;; bst-insert: Int BST -> BST
(check-expect (bst-insert 5 empty)
              (make-node empty empty 5))
(check-expect (bst-insert 2 (make-node empty empty 5))
              (make-node (make-node empty empty 2)
                         empty 5))

(define (bst-insert n t)
  (cond
    [(empty? t) (make-node empty empty n)]
    [(< n (node-key t))
     (make-node (bst-insert n (node-left t))
                (node-right t)
                (node-key t))]
    [(> n (node-key t))
     (make-node (node-left t)
                (bst-insert n (node-right t))
                (node-key t))]
    [else t]))


;; bst->list: BST -> (listof Int)
(check-expect (bst->list empty) empty)
(check-expect (bst->list (make-node empty empty 4))
              (list 4))

(define (bst->list t)
  (bst->list/acc t empty))


;; bst->list/acc: BST (listof Int) -> (listof Int)
(check-expect (bst->list/acc empty (list 5 6))
              (list 5 6))
(check-expect (bst->list/acc
               (make-node empty empty 3)
               (list 5 6))
              (list 3 5 6))

(define (bst->list/acc t acc)
  (cond
    [(empty? t) acc]
    [else
     (bst->list/acc
      (node-left t)
      (cons (node-key t)
            (bst->list/acc (node-right t) acc)))]))


;; list->balanced: (listof Int) -> BST
(check-expect (list->balanced empty) empty)
(check-expect (list->balanced (list 1))
              (make-node empty empty 1))

(define (list->balanced lst)
  (result-tree (build-tree (length lst) lst)))


;; build-tree: Nat (listof Int) -> Result
(check-expect (build-tree 0 (list 1 2))
              (make-result empty (list 1 2)))
(check-expect (build-tree 1 (list 1 2))
              (make-result (make-node empty empty 1)
                           (list 2)))

(define (build-tree n lst)
  (cond
    [(zero? n) (make-result empty lst)]
    [else
     (build-right
      (build-tree (quotient n 2) lst)
      (- n 1 (quotient n 2)))]))


;; build-right: Result Nat -> Result
(check-expect
 (build-right (make-result empty (list 2 3)) 0)
 (make-result (make-node empty empty 2) (list 3)))
(check-expect
 (build-right (make-result empty (list 2 3 4)) 1)
 (make-result
  (make-node empty (make-node empty empty 3) 2)
  (list 4)))

(define (build-right left-result right-size)
  (combine-results
   left-result
   (build-tree right-size
               (rest (result-rest left-result)))))


;; combine-results: Result Result -> Result
(check-expect
 (combine-results
  (make-result empty (list 2 3))
  (make-result empty (list 3)))
 (make-result (make-node empty empty 2) (list 3)))
(check-expect
 (combine-results
  (make-result (make-node empty empty 1) (list 2 3))
  (make-result (make-node empty empty 3) empty))
 (make-result
  (make-node (make-node empty empty 1)
             (make-node empty empty 3)
             2)
  empty))

(define (combine-results left-result right-result)
  (make-result
   (make-node
    (result-tree left-result)
    (result-tree right-result)
    (first (result-rest left-result)))
   (result-rest right-result)))


;; Additional tests
(check-expect (rand->balanced empty) empty)
(check-expect (rand->balanced (list 7))
              (make-node empty empty 7))

(check-expect (rand->balanced (list 2 1))
              (make-node
               (make-node empty empty 1)
               empty
               2))

(check-expect (rand->balanced (list 9 3 6))
              (make-node
               (make-node empty empty 3)
               (make-node empty empty 9)
               6))

(check-expect (rand->balanced (list 4 1 3 2))
              (make-node
               (make-node
                (make-node empty empty 1)
                empty
                2)
               (make-node empty empty 4)
               3))

(check-expect (rand->balanced (list 4 2 1 3 5))
              (make-node
               (make-node
                (make-node empty empty 1)
                empty
                2)
               (make-node
                (make-node empty empty 4)
                empty
                5)
               3))

(check-expect
 (rand->balanced (list 5 2 7 1 3 6 4))
 (make-node
  (make-node
   (make-node empty empty 1)
   (make-node empty empty 3)
   2)
  (make-node
   (make-node empty empty 5)
   (make-node empty empty 7)
   6)
  4))

(check-expect (rand->balanced (list 0 -5 8 -2 3))
              (make-node
               (make-node
                (make-node empty empty -5)
                empty
                -2)
               (make-node
                (make-node empty empty 3)
                empty
                8)
               0))

(check-expect (rand->balanced (list 1 2 3))
              (make-node
               (make-node empty empty 1)
               (make-node empty empty 3)
               2))

(check-expect (rand->balanced (list 3 2 1))
              (make-node
               (make-node empty empty 1)
               (make-node empty empty 3)
               2))

(check-expect
 (bst->list (rand->balanced
             (list 10 4 17 2 8 15 20 1 6 12 18)))
 (list 1 2 4 6 8 10 12 15 17 18 20))

(check-expect
 (rand->balanced (list 8 3 10 1 6 14 4 7 13))
 (make-node
  (make-node
   (make-node (make-node empty empty 1)
              empty
              3)
   (make-node empty empty 6)
   4)
  (make-node
   (make-node (make-node empty empty 8)
              empty
              10)
   (make-node empty empty 14)
   13)
  7))
