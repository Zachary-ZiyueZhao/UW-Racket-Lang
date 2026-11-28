;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname A4a) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right sz))

(define (tree-size t)
  (cond
    [(empty? t) 0]
    [else (node-sz t)]))

(define (height sz)
  (cond
    [(zero? sz) 0]
    [else (add1 (height (quotient sz 2)))]))

(define (full? t allowed-height)
  (= (tree-size t)
     (sub1 (expt 2 allowed-height))))

(define (scan t allowed-height)
  (cond
    [(empty? t) empty]
    [(not (full? (node-left t)
                 (sub1 allowed-height)))
     (cons 'left
           (scan (node-left t)
                 (sub1 allowed-height)))]
    [else
     (cons 'right
           (scan (node-right t)
                 (sub1 allowed-height)))]))

(define (mh t path)
  (cond
    [(empty? path)
     (make-node empty empty 1)]

    [(symbol=? (first path) 'left)
     (make-node
      (mh (node-left t) (rest path))
      (node-right t)
      (add1 (node-sz t)))]

    [else
     (make-node
      (node-left t)
      (mh (node-right t) (rest path))
      (add1 (node-sz t)))]))

(check-expect (tree-grow-min two-right) full-3)
(check-expect (tree-grow-min full-3) (make-node two-left leaf 4))

(define (tree-grow-min t)
  (mh t
      (scan t
            (height (add1 (tree-size t))))))

(check-expect
 (tree-grow-min empty)
 leaf)

(check-expect
 (tree-grow-min leaf)
 two-left)

(check-expect
 (tree-grow-min two-left)
 full-3)

(check-expect
 (tree-grow-min min-4)
 min-5)

(check-expect (tree-shrink-min two-right) leaf)
(check-expect (tree-shrink-min full-7) (make-node two-right full-3 6))

(define (tree-shrink-min t)
  (cond
    [(= (node-sz t) (expt 2 (sub1 (height (tree-size t))))) (perfect-tree (sub1 (height (tree-size t))))]
    [else (tsmhelper t (scan-leaf t))]))

(define (scan-leaf t)
  (cond
    [(empty? t) empty]
    [(and (empty? (node-left t)) (empty? (node-right t))) empty]
    [(empty? (node-left t))
     (cons 'right (scan-leaf (node-right t)))]
    [else
     (cons 'left (scan-leaf (node-left t)))]))

(define (tsmhelper t p)
  (cond
    [(empty? p) empty]
    [(symbol=? (first p) 'left) (make-node (tsmhelper (node-left t) (rest p)) (node-right t) (sub1 (node-sz t)))]
    [else (make-node (node-left t) (tsmhelper (node-right t) (rest p)) (sub1 (node-sz t)))]))

(define (perfect-tree h) (perfect-helper h empty))

(define (perfect-helper h t)
  (cond
    [(= h 0) t]
    [else (perfect-helper (sub1 h) (make-node t t (add1 (* 2 (tree-size t)))))]))

(define leaf
  (make-node empty empty 1))

(define two-left
  (make-node leaf empty 2))

(define two-right
  (make-node empty leaf 2))

(define full-3
  (make-node leaf leaf 3))

(define min-4
  (make-node empty full-3 4))

(define min-5
  (make-node leaf full-3 5))

(define full-7
  (make-node full-3 full-3 7))

(check-expect (perfect-tree 0) empty)
(check-expect (perfect-tree 1) leaf)
(check-expect (perfect-tree 2) full-3)
(check-expect (perfect-tree 3) full-7)

(check-expect
 (scan-leaf leaf)
 empty)

(check-expect
 (scan-leaf two-left)
 (list 'left))

(check-expect
 (scan-leaf two-right)
 (list 'right))

(check-expect
 (scan-leaf full-3)
 (list 'left))

(check-expect
 (scan-leaf min-4)
 (list 'right 'left))

(check-expect
 (scan-leaf min-5)
 (list 'left))

(check-expect
 (tsmhelper full-3 (list 'left))
 two-right)

(check-expect
 (tsmhelper full-3 (list 'right))
 two-left)

(check-expect
 (tsmhelper min-5 (list 'left))
 min-4)

(check-expect
 (tree-shrink-min leaf)
 empty)

(check-expect
 (tree-shrink-min two-left)
 leaf)

(check-expect
 (tree-shrink-min full-3)
 two-right)

(check-expect
 (tree-shrink-min min-4)
 full-3)

(check-expect
 (tree-shrink-min min-5)
 min-4)
