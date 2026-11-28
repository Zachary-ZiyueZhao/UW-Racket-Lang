;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5a) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;; * empty, or
;; * (make-node BST BST Int) such that:
;;   - all the keys in left are less than key
;;   - all the keys in right are greater than key
;;   - left and right are both BSTs


;; take: (listof Any) Nat -> (listof Any)

;; Examples:
(check-expect (take (list 1 2 3 4) 2) (list 1 2))
(check-expect (take (list 'a 'b) 0) empty)

(define (take lst n)
  (cond
    [(= n 0) empty]
    [else (cons (first lst)
                (take (rest lst) (sub1 n)))]))

;; Tests:
(check-expect (take empty 0) empty)
(check-expect (take (list 7) 1) (list 7))
(check-expect (take (list 1 2 3) 3) (list 1 2 3))
(check-expect (take (list 'a "hello" true 9) 3)
              (list 'a "hello" true))


;; drop: (listof Any) Nat -> (listof Any)

;; Examples:
(check-expect (drop (list 1 2 3 4) 2) (list 3 4))
(check-expect (drop (list 'a 'b) 0) (list 'a 'b))

(define (drop lst n)
  (cond
    [(= n 0) lst]
    [else (rest (drop lst (sub1 n)))]))

;; Tests:
(check-expect (drop empty 0) empty)
(check-expect (drop (list 7) 1) empty)
(check-expect (drop (list 1 2 3) 3) empty)
(check-expect (drop (list 'a "hello" true 9) 1)
              (list "hello" true 9))