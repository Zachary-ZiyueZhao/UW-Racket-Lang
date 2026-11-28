;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname A5c) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct node (left right key))
;; A BST is either:
;; * empty, or
;; * (make-node BST BST Int) such that:
;;   - all the keys in left are less than key
;;   - all the keys in right are greater than key
;;   - left and right are both BSTs


;; A Tree is either empty or (make-node Tree Tree Any).

;; valid-keys?: Tree -> Boolean

;; Examples:
(check-expect (valid-keys? empty) true)
(check-expect (valid-keys? (make-node empty empty 5)) true)

(define (valid-keys? t)
  (cond
    [(empty? t) true]
    [(not (integer? (node-key t))) false]
    [else (and (valid-keys? (node-left t)) (valid-keys? (node-right t)))]))

;; Tests:
(check-expect (valid-keys? (make-node empty empty "five")) false)
(check-expect (valid-keys? (make-node empty empty 1/2)) false)
(check-expect
 (valid-keys? (make-node (make-node empty empty -3)
                        (make-node empty empty 7)
                        0))
 true)
(check-expect
 (valid-keys? (make-node empty
                        (make-node empty empty 'a)
                        5))
 false)

;; Key ordering is not checked by this function.
(check-expect
 (valid-keys? (make-node (make-node empty empty 8) empty 5))
 true)


;; valid-struct?: Any (anyof Int false) (anyof Int false) -> Boolean

;; Examples:
(check-expect (valid-struct? empty false false) true)
(check-expect
 (valid-struct? (make-node empty empty 3) 1 5)
 true)

(define (valid-struct? t lower upper)
  (cond
    [(empty? t) true]
    [(not (node? t)) false]
    [(not (integer? (node-key t))) false]
    [else
     (and
      (or (false? lower)
          (> (node-key t) lower))
      (or (false? upper)
          (< (node-key t) upper))
      (valid-struct? (node-left t) lower (node-key t))
      (valid-struct? (node-right t) (node-key t) upper))]))

;; Tests:
(check-expect (valid-struct? 'a false false) false)
(check-expect
 (valid-struct? (make-node empty empty "three") false false)
 false)
(check-expect
 (valid-struct? (make-node 1 empty 3) false false)
 false)

;; Bounds are strict.
(check-expect
 (valid-struct? (make-node empty empty 3) 3 5)
 false)
(check-expect
 (valid-struct? (make-node empty empty 5) 1 5)
 false)

;; Either bound may be absent.
(check-expect
 (valid-struct? (make-node empty empty -3) false 0)
 true)
(check-expect
 (valid-struct? (make-node empty empty 7) 0 false)
 true)

;; A deeper node violates an ancestor's upper bound.
(check-expect
 (valid-struct?
  (make-node
   (make-node empty (make-node empty empty 12) 5)
   empty
   10)
  false false)
 false)


;; all-nodes?: Any -> Boolean

;; Examples:
(check-expect (all-nodes? empty) true)
(check-expect (all-nodes? (make-node empty empty 5)) true)

(define (all-nodes? t)
  (cond
    [(empty? t) true]
    [(not (node? t)) false]
    [else (and
           (all-nodes? (node-left t))
           (all-nodes? (node-right t)))]))

;; Tests:
(check-expect (all-nodes? 5) false)
(check-expect (all-nodes? (list 1 2 3)) false)
(check-expect (all-nodes? (make-node 2 empty 5)) false)
(check-expect
 (all-nodes? (make-node empty (make-node empty 8 7) 5))
 false)

;; Any key type is allowed in a NodeTree.
(check-expect
 (all-nodes? (make-node empty empty "five"))
 true)
(check-expect
 (all-nodes? (make-node (make-node empty empty 2) empty 5))
 true)


;; bst?: Any -> Boolean

;; Examples:
(check-expect (bst? empty) true)
(check-expect (bst? (make-node empty empty 5)) true)

(define (bst? t)
  (and (all-nodes? t)
       (valid-keys? t)
       (valid-struct? t false false)))

;; Tests:
(check-expect (bst? 1) false)
(check-expect (bst? "hello") false)
(check-expect (bst? (make-node empty empty 1/2)) false)
(check-expect (bst? (make-node 2 empty 5)) false)

;; Valid tree with negative, zero, and positive keys.
(check-expect
 (bst? (make-node (make-node empty empty -3)
                  (make-node empty empty 7)
                  0))
 true)

;; Valid trees with only one child.
(check-expect
 (bst? (make-node (make-node empty empty 2) empty 5))
 true)
(check-expect
 (bst? (make-node empty (make-node empty empty 8) 5))
 true)

;; Incorrect ordering.
(check-expect
 (bst? (make-node (make-node empty empty 8) empty 5))
 false)
(check-expect
 (bst? (make-node empty (make-node empty empty 2) 5))
 false)

;; Duplicate keys.
(check-expect
 (bst? (make-node (make-node empty empty 5) empty 5))
 false)

;; 12 cannot appear in the left subtree of 10.
(check-expect
 (bst? (make-node
        (make-node empty (make-node empty empty 12) 5)
        empty
        10))
 false)

;; 8 cannot appear in the right subtree of 10.
(check-expect
 (bst? (make-node
        empty
        (make-node (make-node empty empty 8) empty 15)
        10))
 false)

;; tree-height: BST -> Nat

(define (tree-height t)
  (cond
    [(empty? t) 0]
    [else (add1 (max (tree-height (node-left t)) (tree-height (node-right t))))]))

;; count-node: BST -> Nat

(define (count-node t)
  (cond
    [(empty? t) 0]
    [else (+ 1 (count-node (node-left t)) (count-node (node-right t)))]))

;; full?: BST -> Boolean

(define (full? t)
  (cond
    [(empty? t) true]
    [(and (empty? (node-left t)) (empty? (node-right t)))
     (and (full? (node-left t)) (full? (node-right t)))]
    [(and (not (empty? (node-left t))) (not (empty? (node-right t))))
     (and (full? (node-left t)) (full? (node-right t)))]
    [else false]))

;; perfect?: BST -> Boolean

(define (perfect? t)
  (= (count-node t) (sub1 (expt 2 (tree-height t)))))

;; combine-sizes: (anyof Nat false) (anyof Nat false)
;;                -> (anyof Nat false)
(define (combine-sizes left right)
  (cond
    [(or (false? left) (false? right)) false]
    [(> (abs (- left right)) 1) false]
    [else (+ 1 left right)]))

;; balanced-size: BST -> (anyof Nat false)
(define (balanced-size t)
  (cond
    [(empty? t) 0]
    [else (combine-sizes
           (balanced-size (node-left t))
           (balanced-size (node-right t)))]))

;; balanced?: BST -> Boolean
(define (balanced? t)
  (not (false? (balanced-size t))))

;; Tests for tree-height:
(check-expect (tree-height empty) 0)
(check-expect (tree-height (make-node empty empty 5)) 1)
(check-expect
 (tree-height (make-node (make-node empty empty 2) empty 5))
 2)

;; Tests for count-node:
(check-expect (count-node empty) 0)
(check-expect (count-node (make-node empty empty 5)) 1)
(check-expect
 (count-node (make-node (make-node empty empty 2)
                        (make-node empty empty 8)
                        5))
 3)

;; Tests for full?:
(check-expect (full? empty) true)
(check-expect (full? (make-node empty empty 5)) true)
(check-expect (full? (make-node (make-node empty empty 2) empty 5)) false)
(check-expect
 (full? (make-node (make-node (make-node empty empty 1)
                              (make-node empty empty 3)
                              2)
                   (make-node empty empty 8)
                   5))
 true)

;; Tests for perfect?:
(check-expect (perfect? empty) true)
(check-expect (perfect? (make-node empty empty 5)) true)
(check-expect
 (perfect? (make-node (make-node empty empty 2) empty 5))
 false)
(check-expect
 (perfect? (make-node (make-node empty empty 2)
                      (make-node empty empty 8)
                      5))
 true)

;; Tests for balanced?:
(check-expect (balanced? empty) true)
(check-expect (balanced? (make-node empty empty 5)) true)
(check-expect
 (balanced? (make-node (make-node empty empty 2) empty 5))
 true)
(check-expect
 (balanced? (make-node (make-node (make-node empty empty 1) empty 2)
                             empty
                             5))
 false)
(check-expect
 (balanced? (make-node (make-node (make-node empty empty 1)
                                  (make-node empty empty 3)
                                  2)
                        (make-node empty empty 8)
                        5))
 false)