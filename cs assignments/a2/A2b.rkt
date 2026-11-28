;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A2b) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define (step-fib-helper a b n)
  (if (= n 0)
      a
      (step-fib-helper b (+ a b) (- n 1))))
(define (step-fib n)
  (- (* 9 (step-fib-helper 1 1 n)) 6))

(define (floor-log2 n)
  (if (< n 2)
      0
      (+ 1 (floor-log2 (quotient n 2)))))
(define (step-count-k n)
  (+ (+ n 3) (* n 4)))
(define (step-count-l n)
  (- (+ (expt 2 (+ n 3)) (expt 2 n)) 6))
(define (step-count-m n)
  (if (zero? n)
      3
      (+ (* (floor-log2 n) 5) 8)))
(define (step-count-n n)
  (if (zero? n)
      3
      (+ (* (floor-log2 n) 5) 8)))
(define (step-count-o n)
  (if (zero? n)
      3
      (- (* (expt 2 (floor-log2 n)) 18) 6)))

(define (compare-steps-k n)
  (cond
    [(< (step-fib n) (step-count-k n)) 'fewer]
    [(= (step-fib n) (step-count-k n)) 'same]
    [(> (step-fib n) (step-count-k n)) 'more]))
(define (compare-steps-l n)
  (cond
    [(< (step-fib n) (step-count-l n)) 'fewer]
    [(= (step-fib n) (step-count-l n)) 'same]
    [(> (step-fib n) (step-count-l n)) 'more]))
(define (compare-steps-m n)
  (cond
    [(< (step-fib n) (step-count-m n)) 'fewer]
    [(= (step-fib n) (step-count-m n)) 'same]
    [(> (step-fib n) (step-count-m n)) 'more]))
(define (compare-steps-o n)
  (cond
    [(< (step-fib n) (step-count-o n)) 'fewer]
    [(= (step-fib n) (step-count-o n)) 'same]
    [(> (step-fib n) (step-count-o n)) 'more]))
(define (step-count-t n) (+ 4 (* 5 n)))