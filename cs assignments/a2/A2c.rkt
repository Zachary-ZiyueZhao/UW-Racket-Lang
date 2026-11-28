;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A2c) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define (gcdd a b i)
  (cond
    [(and (zero? (remainder a i)) (zero? (remainder b i))) i]
    [else (gcdd a b (sub1 i))]))

(check-expect (gcdd 4 8 4) 4)
(check-expect (gcdd 20 8 8) 4)
(check-expect (gcdd 3 8 3) 1)
(check-expect (gcdd 49 56 49) 7)

(define (coprime? a b) (= 1 (gcdd a b (min a b))))

(check-expect (coprime? 3 4) #true)
(check-expect (coprime? 15 20) #false)
(check-expect (coprime? 114514 1919810) #false)
(check-expect (coprime? 2147483647 1) #true)
