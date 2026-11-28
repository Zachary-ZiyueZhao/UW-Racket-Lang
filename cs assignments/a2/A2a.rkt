;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A2a) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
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