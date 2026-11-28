#lang racket
;; Deque
(define (new e) (cons e empty))
(define (push-front e D) (cons e D))
(define (pugh-back e D) (append D (new e)))
(define (front D) (if (empty? D) false (first D)))
(define (back D) (if (empty? D) false (first (reverse D))))
(define (pop-front D) (if (empty? D) empty (rest D)))
(define (pop-back D) (if (empty? D) empty (reverse (rest (reverse D)))))
(define (trim k D)
  (local
    [(define len (length D))
     (define (trim-helper D idx)
       (cond
         [(< idx k) (trim-helper (rest D) (add1 idx))]
         [(>= idx (- len k)) empty]
         [else (cons (first D) (trim-helper (rest D) (add1 idx)))]))]
    (trim-helper D 0)))

(new 5)                          ; '(5)
(push-front 1 '(2 3))             ; '(1 2 3)
(pugh-back 4 '(2 3))              ; '(2 3 4)
(front '(2 3 4))                  ; 2
(back '(2 3 4))                   ; 4
(pop-front '(2 3 4))              ; '(3 4)
(pop-back '(2 3 4))               ; '(2 3)

(front empty)                    ; #f
(back empty)                     ; #f
(pop-front '(7))                  ; '()
(pop-back '(7))                   ; '()

(trim 1 '(1 2 3 4 5))             ; '(2 3 4)
(trim 2 '(1 2 3 4 5))             ; '(3)
(trim 0 '(1 2 3 4 5))             ; '(1 2 3 4 5)
(trim 2 '(1 2 3 4))               ; '()