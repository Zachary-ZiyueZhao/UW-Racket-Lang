#lang lazy

(require (only-in racket/base module)
         "IOStream.rkt")

(module prime-search racket/base
  (provide next-twin-start)

  ;; The candidate is greater than 3 and coprime to 6.
  (define (prime-candidate? n)
    (let loop ([divisor 5])
      (cond
        [(> (* divisor divisor) n) #t]
        [(or (zero? (remainder n divisor))
             (zero? (remainder n (+ divisor 2)))) #f]
        [else (loop (+ divisor 6))])))

  ;; Every twin prime pair after (3 5) starts at 6k - 1.
  (define (next-twin-start start)
    (let loop ([n start])
      (if (and (prime-candidate? n) (prime-candidate? (+ n 2)))
          n
          (loop (+ n 6))))))

(require (submod "." prime-search))
(provide twinprimes)

(define (twinprimes-from start)
  (define n (next-twin-start start))
  ;; Force the two numbers for outstream while leaving the tail lazy.
  (cons (!! (list n (+ n 2)))
        (twinprimes-from (+ n 6))))

(define twinprimes (cons '(3 5) (twinprimes-from 5)))
