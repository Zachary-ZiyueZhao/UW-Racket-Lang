;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A3a) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct thing (a b))
(define u (make-thing 1 2))
(define v (make-thing (make-thing (make-thing 1 2) (make-thing 3 4))  
                      (make-thing (make-thing 5 6) (make-thing 7 8))))
(define w (make-thing 
            (make-thing 
              (make-thing 
                (make-thing 
                  (make-thing 
                    (make-thing 
                      (make-thing 1 2) 3) 4) 5) 6) 7) 8))

(check-expect (sum-thing 0) 0)
(check-expect (sum-thing (make-thing -2 5)) 3)

(define (sum-thing x)
  (cond
    [(number? x) x]
    [else (+ (sum-thing (thing-a x)) (sum-thing (thing-b x)))]))

(check-expect (sum-thing u) 3)
(check-expect (sum-thing (- 0 6)) -6)
(check-expect (sum-thing v) 36)
(check-expect (sum-thing w) 36)

(define (build-thing-helper ab max)
  (cond
    [(= (thing-b ab) max) ab]
    [else (build-thing-helper (make-thing ab (add1 (thing-b ab))) max)]))

(check-expect (build-thing 3 4) (make-thing 3 4))
(check-expect (build-thing -2 0) (make-thing (make-thing -2 -1) 0))

(define (build-thing m n)
  (build-thing-helper (make-thing m (add1 m)) n))

(check-expect (build-thing 1 8) w)
(check-expect (build-thing 1 2) u)
(check-expect (build-thing 2 4) (make-thing (make-thing 2 3) 4))
(check-expect (build-thing 0 3) (make-thing (make-thing (make-thing 0 1) 2) 3))

(define (bton-helper l r)
  (cond
    [(= l r) l]
    [else (make-thing (bton-helper l (quotient (+ l r) 2)) (bton-helper (add1 (quotient (+ l r) 2)) r))]))

(check-expect (build-thing-or-number 1) 1)
(check-expect (build-thing-or-number 4) (make-thing u (make-thing 3 4)))

(define (build-thing-or-number n)
  (bton-helper 1 n))

(check-expect (build-thing-or-number 8) v)
(check-expect (build-thing-or-number 2) u)
(check-expect (build-thing-or-number 1) 1)
(check-expect
 (build-thing-or-number 16)
 (make-thing v
             (make-thing
              (make-thing (make-thing 9 10) (make-thing 11 12))
              (make-thing (make-thing 13 14) (make-thing 15 16)))))
