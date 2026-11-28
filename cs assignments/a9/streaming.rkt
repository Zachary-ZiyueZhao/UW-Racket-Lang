#lang racket
(require "stream.rkt")
(provide stream-map)

(define (stream-map fn s)
  (stream-generate s stream-empty? stream-rest (lambda (remaining) (fn (stream-first remaining)))))