#lang racket
(require "stream.rkt")

;; Number sequence
(define (from n)
  (stream-generate
   n
   (lambda (s) false)
   (lambda (s) (add1 s))
   (lambda (s) s)))

(define s (from 0))
(stream-first s)
(stream-first (stream-rest s))

;; Fibonacci
(define fibs
  (stream-generate
   (list 0 1)
   (lambda (s) false)
   (lambda (s)
     (list
      (second s)
      (+ (first s) (second s))))
   first))

;; Powers of two
(define powers-of-two
  (stream-generate
   1
   (lambda (s) false)
   (lambda (s) (* 2 s))
   (lambda (s) s)))

;; Cumulative sum stream
(define (prefix-sums lst)
  (stream-generate
   (list lst 0)
   (lambda (s) (empty? (first s)))
   (lambda (s)
     (list
      (rest (first s))
      (+ (second s) (first (first s)))))
   (lambda (s) (+ (first (first s)) (second s)))))

(stream->list (prefix-sums '(1 2 3 4 5)))
(stream->list (prefix-sums '()))

;; Final practice Q2(a)
(define (sumstream lst)
  (stream-generate
   (list 0 0) ;; first -> idx; second -> acc
   (lambda (s) false)
   (lambda (s)
     (list
      (modulo (add1 (first s)) (length lst))
      (+ (second s) (list-ref lst (first s)))))
   (lambda (s) (+ (second s) (list-ref lst (first s))))))

(define s3 (sumstream '(1 2 3)))
(stream-first s3)
(stream-first (stream-rest s3))
(stream-first (stream-rest (stream-rest s3)))

(define (sumstream2 lst)
  (stream-generate
   (list lst 0)
   (lambda (s) false)
   (lambda (s)
     (list
      (if (empty? (rest (first s))) lst (rest (first s)))
      (+ (second s) (first (first s)))))
   (lambda (s) (+ (first (first s)) (second s)))))

(define s4 (sumstream2 '(1 2 3)))
(stream-first s4)
(stream-first (stream-rest s4))
(stream-first (stream-rest (stream-rest s4)))
(stream-first (stream-rest (stream-rest (stream-rest s4))))