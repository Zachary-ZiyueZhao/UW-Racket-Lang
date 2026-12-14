#lang racket
(require "Gen.rkt")

(Gen
 '(3 5 2 7)
 0
 (lambda (inp state cont)
   (cond
     [(empty? inp) empty]
     [else
      (cont
       (rest inp)
       (add1 state)
       (list (+ (first inp) state)))])))


(define (prefix-sums/gen lst)
  (Gen
   lst
   0
   (lambda (inp acc cont)
     (cond
       [(empty? inp) empty]
       [else
        (cont
         (rest inp)
         (+ acc (first inp))
         (list (+ acc (first inp))))]))))


;; Q2(b)
(define (sumstream lst)
  (Gen
   lst
   (list 0 0) ;; first -> idx; second -> acc
   (lambda (inp state cont)
     (cont
      inp
      (list (add1 (first state)) (+ (second state) (list-ref lst (modulo (first state) (length lst)))))
      (list (+ (second state) (list-ref lst (modulo (first state) (length lst)))))))))
             