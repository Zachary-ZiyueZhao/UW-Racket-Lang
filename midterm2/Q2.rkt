#lang racket
(define (upper-tri lst)
  (local
    [(define len (length lst))
     (define (remove-prefix n lst start)
       (cond
         [(= start n) lst]
         [else (cons 0 (remove-prefix n (rest lst) (add1 start)))]))
     (define (upper-tri-helper lst idx)
       (cond
         [(= idx len) empty]
         [else
          (cons
           (remove-prefix idx (list-ref lst idx) 0)
           (upper-tri-helper lst (add1 idx)))]))]
    (upper-tri-helper lst 0)))

(upper-tri
 (list (list 1 2 3)
       (list 4 5 6)
       (list 7 8 9)))