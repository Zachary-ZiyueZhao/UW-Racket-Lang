;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5b) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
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

;; evens: (listof Any) -> (listof Any)

;; Examples:
(check-expect (evens (list 0 1 2 3 4 5))
              (list 0 2 4))
(check-expect (evens (list 'a "hello" true))
              (list 'a true))

(define (evens lst)
  (cond
    [(empty? lst) empty]
    [(empty? (rest lst)) lst]
    [else (cons (first lst) (evens (drop lst 2)))]))

;; Tests:
(check-expect (evens empty) empty)
(check-expect (evens (list 'a)) (list 'a))
(check-expect (evens (list 'a 'b)) (list 'a))
(check-expect (evens (list 10 20 30 40 50))
              (list 10 30 50))
(check-expect (evens (list "a" false 'b 7))
              (list "a" 'b))


;; interleave: (listof Any) (listof Any) -> (listof Any)

;; Examples:
(check-expect (interleave (list 1 2) (list 3 4))
              (list 1 3 2 4))
(check-expect
 (interleave (list 'a 6 "boo")
             (list 'b 'x 'blue 'seven 8))
 (list 'a 'b 6 'x "boo" 'blue 'seven 8))

(define (interleave lst1 lst2)
  (cond
    [(empty? lst1)
     (if (empty? lst2)
         empty
         lst2)]
    [else
     (if (empty? lst2)
         lst1
         (cons (first lst1)
               (cons (first lst2)
                     (interleave (rest lst1) (rest lst2)))))]))

;; Tests:
(check-expect (interleave empty empty) empty)
(check-expect (interleave empty (list 'a "hello" true))
              (list 'a "hello" true))
(check-expect (interleave (list 'a "hello" true) empty)
              (list 'a "hello" true))
(check-expect (interleave (list 'a) (list 'b))
              (list 'a 'b))
(check-expect (interleave (list 1 2 3 4) (list 'a 'b))
              (list 1 'a 2 'b 3 4))
(check-expect (interleave (list 1) (list 'a 'b 'c))
              (list 1 'a 'b 'c))