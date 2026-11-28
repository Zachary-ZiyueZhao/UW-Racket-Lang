#lang racket
(require "playscratchandwin.rkt")
(require "scratchandwin.rkt")
(require test-engine/racket-tests)

(check-expect (length (playgame 1)) 1)
(check-expect (length (playgame 2)) 2)
(check-expect (length (playgame 10)) 10)
(check-expect (length (playgame 100)) 100)

(define (get-secrets cards)
  (map (lambda (card)
         (first (scratch card)))
       cards))

(check-expect
 (sort (get-secrets (playgame 5)) <)
 (list 1 2 3 4 5))

(check-expect
 (sort (get-secrets (playgame 10)) <)
 (build-list 10 add1))

(check-expect
 (sort (get-secrets (playgame 100)) <)
 (build-list 100 add1))

(define (valid-game? cards n)
  (and
   (= (length cards) n)
   (andmap
    (lambda (card)
      (local
        [(define result (scratch card))]
        (and
         (list? result)
         (= (length result) 2)
         (= (second result) n))))
    cards)
   (equal?
    (sort (get-secrets cards) <)
    (build-list n add1))))

(check-expect (valid-game? (playgame 1) 1) #true)
(check-expect (valid-game? (playgame 10) 10) #true)
(check-expect (valid-game? (playgame 100) 100) #true)
(check-expect (valid-game? (playgame 1000) 1000) #true)

(test)