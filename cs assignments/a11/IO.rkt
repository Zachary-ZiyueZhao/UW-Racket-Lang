;;Leaderboard ZzacharyzZ
#lang lazy
(require "IOStream.rkt")

;; The recursive call supplies the next element when the tail is requested.
(define (nats-from n)
  (cons n (nats-from (add1 n))))

(define Nats (nats-from 0))

(define (Kill k s)
  (filter (lambda (n) (not (zero? (remainder n k)))) s))

;; One GCD against the fixed product checks the odd primes through 43.
(define screen-primes '(3 5 7 11 13 17 19 23 29 31 37 41 43))
(define screen-bound 43)
(define screen-product (foldl * 1 screen-primes))

(define-struct candidate (n key))

;; Try the odd numbers in order and keep those coprime to the small product.
(define (screened-odds n)
  (let ([more (screened-odds (+ n 2))])
    (if (= (gcd n screen-product) 1)
        (cons (make-candidate n n) more)
        more)))

(define (odds-from n)
  (cons n (odds-from (+ n 2))))

;; The first number left in this stream is prime.
(define (base-sieve s)
  (let ([p (first s)])
    (cons p (base-sieve (Kill p (rest s))))))

(define larger-primes
  (filter (lambda (p) (> p screen-bound))
          (base-sieve (odds-from 3))))

(define-struct factor-table (limit product next))

;; A composite at most bound squared has a prime factor at most bound.
;; Each new table extends the product of primes above the screen bound.
(define (factor-tables bound s product)
  (let ([p (first s)])
    (if (> p bound)
        (make-factor-table (* bound bound)
                           product
                           (factor-tables (+ bound (max 8 (quotient bound 8)))
                                          s
                                          product))
        (factor-tables bound (rest s) (* product p)))))

(define tables (factor-tables screen-bound larger-primes 1))
(define batch-size 8)

(define (skip-candidates count s)
  (if (zero? count)
      s
      (skip-candidates (sub1 count) (rest s))))

(define (multiply-key c product)
  (* (candidate-key c) product))

;; Check several candidates with one GCD against the full table product.
;; If it finds any factors, check the individual keys against that GCD.
(define (prime-batches s table)
  (let ([limit (factor-table-limit table)])
    (if (> (candidate-n (first s)) limit)
        (prime-batches s (factor-table-next table))
        (let* ([after-batch (skip-candidates batch-size s)]
               [fits? (<= (candidate-n (first after-batch)) limit)]
               [batch (take (if fits? batch-size 1) s)]
               [tail (if fits? after-batch (rest s))]
               [common (gcd (foldl multiply-key 1 batch)
                            (factor-table-product table))]
               [survivors (if (= common 1)
                              batch
                              (filter (lambda (c) (= (gcd (candidate-key c) common) 1))
                                      batch))])
          (append survivors (prime-batches tail table))))))

;; Supply the small primes directly since the screen rejects their multiples.
(define primes
  (append (cons 2 screen-primes)
          (map candidate-n
               (prime-batches (screened-odds (+ screen-bound 2)) tables))))

;; After (3 5), each twin pair has the form (6k - 1, 6k + 1).
;; One segment covers 4096 consecutive values of k, with one byte per index.
(define segment-size 4096)
(define flag-radix 256)
(define flag-prefix (expt flag-radix segment-size))
;; Start each byte at 15. Its high hex digit is zero exactly when no prime
;; marks that position. The leading 1 keeps the first byte in the string.
(define guard (+ flag-prefix (* 15 (quotient (sub1 flag-prefix) 255))))
(define mark-cutoff 199)

(define-struct mark-pattern (prime phases))

;; For p > 3, the two neighbors have a factor p when k is congruent to
;; the inverse of 6 or its negative modulo p. Make the marks for this prime
;; for each possible starting phase so later segments can reuse them.
(define (prime-pattern p)
  (let* ([stride (expt flag-radix p)]
         [last (sub1 segment-size)]
         [count (add1 (quotient last p))]
         [pattern (* (expt flag-radix (remainder last p))
                     (quotient (sub1 (expt stride count)) (sub1 stride)))]
         [lower (quotient (add1 (if (= (remainder p 6) 1) (* 5 p) p)) 6)]
         [upper (- p lower)])
    (make-mark-pattern
     p
     (build-list p
                 (lambda (phase)
                   (+ (quotient pattern (expt flag-radix (modulo (- lower phase) p)))
                      (quotient pattern (expt flag-radix (modulo (- upper phase) p)))))))))

(define (small-enough s)
  (if (> (first s) mark-cutoff)
      empty
      (cons (first s) (small-enough (rest s)))))

;; Each prime marks its own two progressions. Adding its mask places one
;; count at every marked index. The counts fit in a byte without carrying.
(define patterns (map prime-pattern (append (rest screen-primes) (small-enough larger-primes))))
(define twin-tables
  (factor-tables mark-cutoff (filter (lambda (p) (> p mark-cutoff)) larger-primes) 1))

(define (segment-flags start)
  (number->string
   (foldl (lambda (pattern sum)
            (+ sum (list-ref (mark-pattern-phases pattern)
                             (remainder start (mark-pattern-prime pattern)))))
          guard
          patterns)
   16))

;; Skip a group of eight indices if its hex text has no letters.
;; An unmarked byte is 0f, so such a group cannot contain an unmarked index.
(define chunk-width 16)

(define (sieve-twins start table)
  (scan-chunks start (segment-flags start) 1 table))

(define (scan-chunks start flags i table)
  (if (> i (* 2 segment-size))
      (sieve-twins (+ start segment-size) table)
      (let* ([end (+ i chunk-width)]
             [chunk (substring flags i end)])
        (if (string=? chunk (string-upcase chunk))
            (scan-chunks start flags end table)
            (sieved-from start flags i end table)))))

(define (sieved-from start flags i end table)
  (cond
    [(= i end) (scan-chunks start flags end table)]
    [(char=? (string-ref flags i) #\0)
     (check-twins start flags i end (* 3 (+ (* 2 start) (sub1 i))) table)]
    [else (sieved-from start flags (+ i 2) end table)]))

;; Check unmarked pairs against primes above the marking cutoff. The table
;; must cover mid + 1 so it can rule out factors of either neighbor.
(define (check-twins start flags i end mid table)
  (cond
    [(>= mid (factor-table-limit table))
     (check-twins start flags i end mid (factor-table-next table))]
    [(= (gcd (sub1 (* mid mid)) (factor-table-product table)) 1)
     (cons (list (sub1 mid) (add1 mid))
           (sieved-from start flags (+ i 2) end table))]
    [else (sieved-from start flags (+ i 2) end table)]))

(define (trial-prime? n p)
  (cond [(> (* p p) n) true]
        [(zero? (remainder n p)) false]
        [else (trial-prime? n (+ p 2))]))

;; Emit the initial pairs separately because the small primes in a pair
;; would otherwise mark their own positions.
(define (seed-twins n)
  (cond [(> n mark-cutoff) empty]
        [(and (trial-prime? n 3) (trial-prime? (+ n 2) 3))
         (cons (list n (+ n 2)) (seed-twins (+ n 2)))]
        [else (seed-twins (+ n 2))]))

(define twinprimes
  (append (seed-twins 3)
          (sieve-twins (add1 (quotient (add1 mark-cutoff) 6)) twin-tables)))
