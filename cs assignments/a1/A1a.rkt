;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A1a) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define (median x y z)
  (cond
    [(and (<= x y) (<= y z)) y]
    [(and (<= z y) (<= y x)) y]
    [(and (<= x z) (<= z y)) z]
    [(and (<= y z) (<= z x)) z]
    [(and (<= z x) (<= x y)) x]
    [(and (<= y x) (<= x z)) x]
  )
)
(median 1 2 2)