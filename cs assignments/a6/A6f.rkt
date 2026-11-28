;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname A6f) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require "avl-cs145.rkt")

;; emptyset: Set
(define emptyset empty)

;; emptyset?: Set -> Bool
(define (emptyset? s)
  (= (sizeavl s) 0))

;; singleton: Nat -> Set
(define (singleton n)
  (insertavl empty n))

;; union: Set Set -> Set
(define (union s1 s2)
  (cond
    [(<= (sizeavl s1) (sizeavl s2)) (insert-all (listavl s1) s2)]
    [else (insert-all (listavl s2) s1)]))

;; insert-all List Set -> Set
(define (insert-all lst avl)
  (cond
    [(empty? lst) avl]
    [else (insertavl (insert-all (rest lst) avl) (first lst))]))

;; member-avl?: AVL -> Boolean
(define (member-avl? t n)
  (cond
    [(= (sizeavl t) 0) false]
    [(= n (node-key t)) true]
    [(< n (node-key t))
     (member-avl? (node-left t) n)]
    [else
     (member-avl? (node-right t) n)]))

;; delete-all: List AVL -> AVL
(define (delete-all lst avl)
  (cond
    [(empty? lst) avl]
    [else
     (delete-all (rest lst)
                 (deleteavl avl (first lst)))]))

;; difference-keep: List AVL AVL -> AVL
(define (difference-keep lst s2 result)
  (cond
    [(empty? lst) result]
    [(member-avl? s2 (first lst))
     (difference-keep (rest lst) s2 result)]
    [else
     (difference-keep
      (rest lst)
      s2
      (insertavl result (first lst)))]))

;; difference: Set Set -> Set
(define (difference s1 s2)
  (cond
    [(<= (sizeavl s2) (sizeavl s1))
     (delete-all (listavl s2) s1)]
    [else
     (difference-keep (listavl s1) s2 empty)]))

;; size: Set -> Nat
(define (size s)
  (sizeavl s))

;; nth: Set Nat -> Nat
(define (nth s i)
  (cond
    [(= i (sizeavl (node-left s))) (node-key s)]
    [(< i (sizeavl (node-left s))) (nth (node-left s) i)]
    [else (nth (node-right s)  (- i (add1 (sizeavl (node-left s)))))]))

;; intersection-keep: List-of-Number AVL AVL -> AVL
;; Keeps elements in lst that also occur in other.
(define (intersection-keep lst other result)
  (cond
    [(empty? lst) result]
    [(member-avl? other (first lst))
     (intersection-keep
      (rest lst)
      other
      (insertavl result (first lst)))]
    [else
     (intersection-keep (rest lst) other result)]))

;; intersection: Set Set -> Set
(define (intersection s1 s2)
  (cond
    [(<= (sizeavl s1) (sizeavl s2))
     (intersection-keep (listavl s1) s2 empty)]
    [else
     (intersection-keep (listavl s2) s1 empty)]))

;; Test sets
(define test-a
  (insertavl (insertavl (insertavl empty 1) 3) 5))

(define test-b
  (insertavl (insertavl (insertavl (insertavl empty 3) 4) 5) 7))

(define test-c
  (insertavl (insertavl empty 8) 9))

;; emptyset and emptyset?
(check-expect (emptyset? emptyset) true)
(check-expect (emptyset? test-a) false)
(check-expect (emptyset? (insertavl emptyset 10)) false)

;; singleton
(check-expect (listavl (singleton 5)) (list 5))
(check-expect (size (singleton 10)) 1)

;; size
(check-expect (size emptyset) 0)
(check-expect (size test-a) 3)
(check-expect (size test-b) 4)

;; union
(check-expect (listavl (union test-a test-b))
              (list 1 3 4 5 7))
(check-expect (listavl (union test-a emptyset))
              (list 1 3 5))
(check-expect (listavl (union emptyset test-b))
              (list 3 4 5 7))
(check-expect (listavl (union emptyset emptyset))
              empty)
(check-expect (size (union test-a test-b)) 5)

;; difference: A - B
(check-expect (listavl (difference test-a test-b))
              (list 1))
(check-expect (listavl (difference test-b test-a))
              (list 4 7))
(check-expect (listavl (difference test-a test-a))
              empty)
(check-expect (listavl (difference test-a emptyset))
              (list 1 3 5))
(check-expect (listavl (difference emptyset test-a))
              empty)
(check-expect (listavl (difference test-a test-c))
              (list 1 3 5))

;; intersection
(check-expect (listavl (intersection test-a test-b))
              (list 3 5))
(check-expect (listavl (intersection test-b test-a))
              (list 3 5))
(check-expect (listavl (intersection test-a test-c))
              empty)
(check-expect (listavl (intersection test-a emptyset))
              empty)
(check-expect (listavl (intersection emptyset test-a))
              empty)
(check-expect (listavl (intersection test-a test-a))
              (list 1 3 5))

;; nth
(check-expect (nth test-a 0) 1)
(check-expect (nth test-a 1) 3)
(check-expect (nth test-a 2) 5)
(check-expect (nth test-b 0) 3)
(check-expect (nth test-b 3) 7)