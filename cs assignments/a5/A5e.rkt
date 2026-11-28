;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5e) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;;  * empty, or 
;;  * (make-node BST BST Int) such that:
;;       - all the keys in left are less than key
;;       - all the keys in right are greater than key
;;       - left and right are both BSTs

(define-struct result (tree rest))
;; A Result is a (make-result BST (listof Int))

;; list->balanced: (listof Int) -> BST
(check-expect (list->balanced empty) empty)
(check-expect (list->balanced (list 1)) (make-node empty empty 1))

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
(define (build-right left-result right-size)
  (combine-results
   left-result
   (build-tree right-size
               (rest (result-rest left-result)))))

;; combine-results: Result Result -> Result
(define (combine-results left-result right-result)
  (make-result
   (make-node
    (result-tree left-result)
    (result-tree right-result)
    (first (result-rest left-result)))
   (result-rest right-result)))

;; Additional tests
(check-expect
 (list->balanced (list 1 2 3))
 (make-node
  (make-node empty empty 1)
  (make-node empty empty 3)
  2))

(check-expect
 (list->balanced (list 1 2 3 4 5 6 7))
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

(check-expect
 (list->balanced (list 1 2))
 (make-node
  (make-node empty empty 1)
  empty
  2))