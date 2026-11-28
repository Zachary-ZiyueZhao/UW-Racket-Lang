#lang racket
(define (odds L)
  (local
    [(define len (length L))
     (define (odds-helper L idx)
       (cond
         [(= idx len) empty]
         [(odd? idx) (cons (first L) (odds-helper (rest L) (add1 idx)))]
         [else (odds-helper (rest L) (add1 idx))]))]
    (odds-helper L 0)))
(odds '(1 2 3 4 5 6 7 8 9 0))

(define (run-avg L)
  (local
    [(define len (length L))
     (define (run-avg-helper L idx result)
       (cond
         [(= idx len) result]
         [else (run-avg-helper (rest L) (add1 idx) (cons (/ (+ (first L) (* idx (first result))) (add1 idx)) result))]))]
    (reverse (run-avg-helper (rest L) 1 (cons (first L) empty)))))
(run-avg '(4 0 2 3))

;; (run-avg (list 8 2 2))
;; => (reverse (run-avg-helper (list 2 2) 1 (list 8)))
;; => (reverse (run-avg-helper (list 2) 2
;;                            (cons (/ (+ 2 (* 1 8)) 2) (list 8))))
;; => (reverse (run-avg-helper (list 2) 2 (list 5 8)))
;; => (reverse (run-avg-helper empty 3
;;                             (cons (/ (+ 2 (* 2 5)) 3) (list 5 8))))
;; => (reverse (run-avg-helper empty 3 (list 4 5 8)))
;; => (reverse (list 4 5 8))
;; => (list 8 5 4)