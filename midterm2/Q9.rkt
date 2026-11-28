#lang racket
(require "avl.rkt")

(define (to<= v1 v2) (<= (first v1) (first v2)))

;; The first element in the list represents the place of the element in the deque
(define (new e) (avl-insert (list 0 e) empty))

;; Find the front element in the deque and insert an element with the 'place' before it
(define (push-front e D)
  (avl-insert (list (- (first (avl-min D)) 1) e) D))

;; Find the front element
(define (front D)
  (second (avl-min D)))

;; Delete the front elememt
(define (pop-front D)
  (avl-delete (avl-min D) D))

(define (push-back e D)
  (avl-insert (list (add1 (first (avl-max D))) e) D))

(define (back D)
  (second (avl-max D)))

(define (pop-back D)
  (avl-delete (avl-max D) D))

(define (trim k D)
  (cond
    [(zero? k) D]
    [else (trim (sub1 k) (pop-back (pop-front D)))]))