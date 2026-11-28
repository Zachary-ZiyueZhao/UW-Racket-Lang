;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5f) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;;  * empty, or 
;;  * (make-node BST BST Int) such that:
;;       - all the keys in left are less than key
;;       - all the keys in right are greater than key
;;       - left and right are both BSTs

(check-expect (rand->bst empty) empty)
(check-expect (rand->bst (list 3 1 5))
              (make-node (make-node empty empty 1)
                         (make-node empty empty 5) 3))

;; rand->bst: (listof Int) -> BST
(define (rand->bst lst)
  (cond
    [(empty? lst) empty]
    [else (insert-all (rest lst)
                      (make-node empty empty (first lst)))]))

;; insert-all: (listof Int) BST -> BST
(define (insert-all lst t)
  (cond
    [(empty? lst) t]
    [else (insert-all (rest lst) (bst-insert (first lst) t))]))

;; bst-insert: Int BST -> BST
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

;; Additional tests
(check-expect (rand->bst (list 5))
              (make-node empty empty 5))
(check-expect (rand->bst (list 5 2 8 1 3))
              (make-node
               (make-node
                (make-node empty empty 1)
                (make-node empty empty 3) 2)
               (make-node empty empty 8) 5))