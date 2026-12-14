#lang lazy

(define (keep-first x y) x)
(keep-first 10 (/ 1 0))

(define xs (list 10 (/ 1 0)))
(first xs)
;; (first (rest xs))

;; ===== streaming =====
(define (from n)
  (cons n (from (add1 n))))

(define naturals (from 0))
(first naturals)
(second naturals)

(define naturals2
  (cons 0 (map add1 naturals2)))

(define (prefix-sums lst)
  (define (go pending acc)
    (if (empty? pending)
        empty
        (let ([next-acc (+ acc (first pending))])
          (cons next-acc
                (go (rest pending) next-acc)))))
  (go lst 0))

(define (prefix-sums2 lst)
  (map (lambda (k) (foldl + 0 (take k lst)))
       (build-list (length lst) add1)))

(define (growing-steps start)
  (define (go acc toAdd)
    (let ([next-acc (+ toAdd acc)])
      (cons next-acc
            (go next-acc (add1 toAdd)))))
  (go start 0))

;; Q2(c)
(define (sumstream lst)
  (define (go idx acc)
    (let ([next-acc (+ acc (list-ref lst (modulo idx (length lst))))])
      (cons next-acc
            (go (add1 idx) next-acc))))
  (go 0 0))

;; Q2(c) no helper
(define (sumstream2 lst)
  (let ([x (first lst)])
    (cons x
          (map (lambda (acc) (+ x acc))
               (sumstream (append (rest lst) (list x)))))))