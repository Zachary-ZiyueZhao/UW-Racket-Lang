#lang lazy
(require "Lambda.rkt")

(define (drop-bit x) (If (Z? x) Z (Rest x)))
(define (low-bit x) (If (Z? x) False (First x)))
(define (push-bit bit x)
  (If (And (Not bit) (Z? x)) Z (Cons bit x)))

(define (half-width a b)
  (half-after-one (drop-bit a) (drop-bit b)))
(define (half-after-one a b)
  (If (And (Z? a) (Z? b)) Empty
      (Cons True (half-width (drop-bit a) (drop-bit b)))))

(define (split x k)
  (If (Or (Z? x) (Empty? k)) (Cons Z x)
      (split-bit (First x) (split (Rest x) (Rest k)))))
(define (split-bit bit parts)
  (Cons (push-bit bit (First parts)) (Rest parts)))

(define (shift x k) (If (Z? x) Z (shift-nonzero x k)))
(define (shift-nonzero x k)
  (If (Empty? k) x (Cons False (shift-nonzero x (Rest k)))))

(define (mul-bit-xor a b) (If a (Not b) b))
(define (sub-bit x y borrow a b)
  (push-bit (mul-bit-xor (mul-bit-xor x y) borrow)
            (sub-with-borrow a b (If x (And y borrow) (Or y borrow)))))
(define (sub a b) (sub-with-borrow a b False))
(define (sub-with-borrow a b borrow)
  (If (And (Z? b) (Not borrow)) a
      (sub-bit (low-bit a) (low-bit b) borrow (drop-bit a) (drop-bit b))))

(define (MUL a b)
  (If (Or (Z? a) (Z? b)) Z
      (If (Z? (Rest a)) b
          (If (Z? (Rest b)) a (mul-at-width a b (half-width a b))))))
(define (mul-at-width a b k)
  (mul-parts (split a k) (split b k) k))
(define (mul-parts a b k)
  (mul-halves (First a) (Rest a) (First b) (Rest b) k))
(define (mul-halves al ah bl bh k)
  (define lo (MUL al bl))
  (define hi (MUL ah bh))
  (define total (MUL (ADD al ah) (ADD bl bh)))
  (If (Z? ah) (ADD lo (shift (MUL al bh) k))
      (If (Z? bh) (ADD lo (shift (MUL ah bl) k))
          (ADD lo (shift (ADD (sub (sub total hi) lo) (shift hi k)) k)))))