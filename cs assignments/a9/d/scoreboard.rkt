#lang racket
(require "stream.rkt" "ordered-set.rkt" "total-order.rkt")
(provide scoreboard)

(define (find-player players name)
  (local [(define candidate (os-after players (list 'player name)))]
    (if (and (to? candidate) (string=? name (second candidate)))
        candidate
        false)))

(define (replace-record records old new)
  (os-union (if old (os-difference records (os-singleton old)) records)
            (os-singleton new)))

(define (ranking-stream ranking)
  (stream-generate (os-min ranking)
                   (lambda (row) (equal? row to-min-ident))
                   (lambda (row) (os-after ranking row))
                   second))

(define (make-turn remaining players ranking)
  (cond
    [(stream-empty? remaining) empty]
    [else
     (local [(define event (stream-first remaining))
             (define name (first event))
             (define amount (second event))
             (define old (find-player players name))
             (define total (+ amount (if old (third old) 0)))
             (define new-players
               (replace-record players old (list 'player name total)))
             (define old-rank (if old (list 'rank name (third old)) false))
             (define new-ranking
               (replace-record ranking old-rank (list 'rank name total)))]
       (list remaining new-players new-ranking
             (list name amount total (ranking-stream new-ranking))))]))

(define (scoreboard events)
  (stream-generate (make-turn events os-empty os-empty)
                   empty?
                   (lambda (turn)
                     (make-turn (stream-rest (first turn)) (second turn) (third turn)))
                   fourth))