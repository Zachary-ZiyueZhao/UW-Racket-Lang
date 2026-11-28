;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A4c) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define (tree-count n)
  (cond
    [(< n 0) 0]
    [(= n 0) 1]
    [else (* (/ (* 2 (sub1 (* 2 n))) (add1 n)) (tree-count (sub1 n)))]))

(check-expect (tree-count -1) 0)
(check-expect (tree-count 0) 1)
(check-expect (tree-count 1) 1)
(check-expect (tree-count 2) 2)
(check-expect (tree-count 3) 5)
(check-expect (tree-count 5) 42)