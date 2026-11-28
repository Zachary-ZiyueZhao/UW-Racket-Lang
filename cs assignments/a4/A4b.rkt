;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A4b) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))

(define bst
  (make-node
   (make-node
    (make-node empty empty 1)
    (make-node
     (make-node empty empty 6)
     empty
     7)
    4)
   (make-node
    (make-node
     empty
     (make-node empty empty 15)
     13)
    (make-node
     (make-node empty empty 22)
     empty
     25)
    18)
   10))

(define (find-bst-path t n)
  (cond
    [(empty? t) empty]
    [(= (node-key t) n) empty]
    [(< (node-key t) n) (cons 'right (find-bst-path (node-right t) n))]
    [else (cons 'left (find-bst-path (node-left t) n))]))

(define (insert-bst-helper t n p)
  (cond
    [(empty? p) (if (empty? t) (make-node empty empty n) t)]
    [(symbol=? 'left (first p)) (make-node (insert-bst-helper (node-left t) n (rest p)) (node-right t) (node-key t))]
    [else  (make-node (node-left t) (insert-bst-helper (node-right t) n (rest p)) (node-key t))]))

(check-expect
 (insert-bst empty 5)
 (make-node empty empty 5))

(check-expect
 (insert-bst bst 13)
 bst)

(define (insert-bst t n)
  (insert-bst-helper t n (find-bst-path t n)))

(check-expect
 (insert-bst (make-node empty empty 5) 3)
 (make-node
  (make-node empty empty 3)
  empty
  5))

(check-expect
 (insert-bst (make-node empty empty 5) 8)
 (make-node
  empty
  (make-node empty empty 8)
  5))

(check-expect
 (scan-all (insert-bst bst 14))
 (list 1 4 6 7 10 13 14 15 18 22 25))

(check-expect
 (scan-all (insert-bst bst 0))
 (list 0 1 4 6 7 10 13 15 18 22 25))

(check-expect
 (insert-bst (make-node empty empty 5) 5)
 (make-node empty empty 5))

(check-expect
 (insert-bst empty -2)
 (make-node empty empty -2))

(check-expect
 (delete-bst leaf-5 5)
 empty)

(check-expect
 (delete-bst bst-tricky 10)
 (make-node
  (make-node empty empty 6)
  (make-node empty empty 15)
  7))

(define (delete-bst t n)
  (cond
    [(empty? t) t]
    [(< n (node-key t)) (make-node (delete-bst (node-left t) n) (node-right t) (node-key t))]
    [(> n (node-key t)) (make-node (node-left t) (delete-bst (node-right t) n) (node-key t))]
    [else (delete-helper t)]))

(define (delete-helper t)
  (cond
    [(and (empty? (node-left t)) (empty? (node-right t))) empty]
    [(and (empty? (node-left t)) (not (empty? (node-right t)))) (node-right t)]
    [(and (not (empty? (node-left t))) (empty? (node-right t))) (node-left t)]
    [else (make-node (find-and-delete (node-left t)) (node-right t) (maxval (node-left t)))]))

(define (maxval t)
  (cond
    [(empty? (node-right t)) (node-key t)]
    [else (maxval (node-right t))]))

(define (find-and-delete t)
  (cond
    [(empty? (node-right t)) (node-left t)]
    [else (make-node (node-left t) (find-and-delete (node-right t)) (node-key t))]))

(define leaf-3
  (make-node empty empty 3))

(define leaf-5
  (make-node empty empty 5))

(define leaf-7
  (make-node empty empty 7))

(define bst-small
  (make-node leaf-3 leaf-7 5))

(define bst-tricky
  (make-node
   (make-node
    (make-node empty empty 6)
    empty
    7)
   (make-node empty empty 15)
   10))

(check-expect
 (delete-bst empty 5)
 empty)

(check-expect
 (delete-bst bst-small 100)
 bst-small)

(check-expect
 (delete-bst (make-node leaf-3 empty 5) 5)
 leaf-3)

(check-expect
 (delete-bst (make-node empty leaf-7 5) 5)
 leaf-7)

(check-expect
 (combine-bst empty empty)
 empty)

(check-expect
 (combine-bst leaf-3 leaf-3)
 leaf-3)

(define (combine-bst t1 t2)
  (cond
    [(empty? t1) t2]
    [(empty? t2) t1]
    [else (insert-all (scan-all t1) t2)]))

(define (scan-all t)
  (cond
    [(empty? t) empty]
    [else (append (scan-all (node-left t)) (cons (node-key t) (scan-all (node-right t))))]))
(define (insert-all lst t)
  (cond
    [(empty? lst) t]
    [else (insert-all (rest lst) (insert-bst t (first lst)))]))

(check-expect
 (combine-bst empty bst)
 bst)

(check-expect
 (combine-bst bst empty)
 bst)

(check-expect
 (scan-all (combine-bst bst leaf-3))
 (list 1 3 4 6 7 10 13 15 18 22 25))

(check-expect
 (scan-all (combine-bst bst-small (make-node empty empty 4)))
 (list 3 4 5 7))

(check-expect
 (combine-bst leaf-3 leaf-7)
 (make-node leaf-3 empty 7))

(check-expect
 (combine-bst bst-small leaf-5)
 bst-small)
