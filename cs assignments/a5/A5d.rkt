;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5d) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;;  * empty, or
;;  * (make-node BST BST Int) such that:
;;       - all the keys in left are less than key
;;       - all the keys in right are greater than key
;;       - left and right are both BSTs

;; bst->list: BST -> (listof Int)
(check-expect (bst->list empty) empty)
(check-expect (bst->list (make-node empty empty 5)) (list 5))

(define (bst->list t)
  (bst->list/acc t empty))

;; bst->list/acc: BST (listof Int) -> (listof Int)
(check-expect (bst->list/acc empty (list 7 8)) (list 7 8))
(check-expect (bst->list/acc (make-node empty empty 3) (list 5 7))
              (list 3 5 7))

(define (bst->list/acc t acc)
  (cond
    [(empty? t) acc]
    [else
     (bst->list/acc
      (node-left t)
      (cons (node-key t)
            (bst->list/acc (node-right t) acc)))]))

;; Additional tests
(define tree1
  (make-node
   (make-node empty empty 2)
   (make-node empty empty 8)
   5))

(define tree2
  (make-node
   (make-node
    (make-node empty empty 1)
    empty
    3)
   (make-node
    empty
    (make-node empty empty 10)
    8)
   5))

(check-expect (bst->list tree1) (list 2 5 8))
(check-expect (bst->list tree2) (list 1 3 5 8 10))
(check-expect (bst->list
               (make-node empty
                          (make-node empty empty 9)
                          4))
              (list 4 9))
(check-expect (bst->list
               (make-node (make-node empty empty -5)
                          empty
                          0))
              (list -5 0))
(check-expect (bst->list/acc tree1 (list 10 12))
              (list 2 5 8 10 12))
