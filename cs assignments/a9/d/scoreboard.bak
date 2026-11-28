#lang racket
(require "stream.rkt" "ordered-set.rkt" "total-order.rkt")
(provide scoreboard)

(define (find-player players name)
  (local [(define candidate (os-after players (list name)))]
    (if (and (to? candidate) (string=? name (first candidate)))
        candidate
        false)))

(define (make-turn remaining players)
  (cond
    [(stream-empty? remaining) empty]
    [else
     (local [(define event (stream-first remaining))
             (define name (first event))
             (define amount (second event))
             (define old (find-player players name))
             (define total (+ amount (if old (second old) 0)))
             (define others (if old (os-difference players (os-singleton old)) players))
             (define updated (os-union others (os-singleton (list name total))))
             (define leader (first (os-op updated)))]
       (list remaining updated (list name amount total leader)))]))

(define (scoreboard events)
  (stream-generate (make-turn events os-empty)
                   empty?
                   (lambda (turn) (make-turn (stream-rest (first turn)) (second turn)))
                   third))