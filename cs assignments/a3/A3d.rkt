;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A3d) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right))
;; Test
(define leaf (make-node empty empty))
(define two-left (make-node leaf empty))
(define full-3 (make-node leaf leaf))
(define min-4 (make-node empty full-3))
(define min-5 (make-node leaf full-3))

(define (H n m)
  (cond
    [(<= n 0) 0]
    [(= n 1) m]
    [else (H (quotient n 2) (add1 m))]))

(define (tree-height t)
  (if (empty? t) 0
  (- (thh t 0) 2)))

(define (thh t h)
  (if (equal? t 1) 1
  (+ h (add1 (max (thh (nd t 'left) h) (thh (nd t 'right) h))))))

(define (nd n x)
  (cond
    [(equal? x 'left) (if (empty? n) 1 (node-left n))]
    [else (if (empty? n) 1 (node-right n))]))

(define (count t)
  (cond
    [(empty? t) 0]
    [else (add1 (+ (count (node-left t)) (count (node-right t))))]))

(define t (make-node (make-node (make-node empty empty) (make-node (make-node empty empty) empty)) (make-node (make-node empty empty) empty)))
(check-expect (H (count t) 1) 3)
(check-expect (tree-height t) 4)

(define (len p)
  (cond
    [(empty? p) 0]
    [else (add1 (len (rest p)))]))

(define (compare-path lp rp)
  (cond
    [(<= (len lp) (len rp)) lp]
    [else rp]))

(define (scan t)
  (cond
    [(empty? t) empty]
    [else (compare-path (cons 'left (scan (node-left t))) (cons 'right (scan (node-right t))))]))   

(define (tgmhelper t p)
  (cond
    [(empty? p) (make-node empty empty)]
    [(symbol=? (first p) 'left) (make-node (tgmhelper (node-left t) (rest p)) (node-right t))]
    [else (make-node (node-left t) (tgmhelper (node-right t) (rest p)))]))

(check-expect (tree-grow-min empty) leaf)
(check-expect (tree-grow-min leaf) two-left)

(define (tree-grow-min t)
  (tgmhelper t (scan t)))

(define (perfect-tree h) (perfect-helper h empty))

(define (perfect-helper h t)
  (cond
    [(= h 0) t]
    [else (perfect-helper (sub1 h) (make-node t t))]))

(check-expect (tree-shrink-min leaf) empty)
(check-expect (tree-shrink-min full-3) (make-node empty leaf))

(define (tree-shrink-min t)
  (cond
    [(= (count t) (expt 2 (sub1 (tree-height t)))) (perfect-tree (sub1 (tree-height t)))]
    [else (tsmhelper t (scan-leaf t))]))

(define (scan-leaf t)
  (cond
    [(and (empty? (node-left t)) (empty? (node-right t))) empty]
    
    [(empty? (node-left t)) (cons 'right (scan-leaf (node-right t)))]
    [(empty? (node-right t)) (cons 'left (scan-leaf (node-left t)))]

    [else (compare-path (cons 'left (scan-leaf (node-left t))) (cons 'right (scan-leaf (node-right t))))]))

(define (tsmhelper t p)
  (cond
    [(empty? p) empty]
    [(symbol=? (first p) 'left) (make-node (tsmhelper (node-left t) (rest p)) (node-right t))]
    [else (make-node (node-left t) (tsmhelper (node-right t) (rest p)))]))

(check-expect
 (tree-grow-min two-left)
 full-3)

(check-expect
 (tree-grow-min min-4)
 min-5)

(check-expect
 (count (tree-grow-min full-3))
 4)

(check-expect
 (tree-height (tree-grow-min full-3))
 3)

(check-expect
 (tree-shrink-min min-5)
 min-4)

(check-expect
 (tree-shrink-min two-left)
 leaf)

(check-expect
 (tree-shrink-min min-4)
 full-3)

(check-expect
 (count (tree-shrink-min min-5))
 4)

(check-expect
 (tree-shrink-min
  (tree-grow-min (perfect-tree 3)))
 (perfect-tree 3))