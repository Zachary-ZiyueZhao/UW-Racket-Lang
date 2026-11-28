#lang racket
(require rackunit rackunit/text-ui "functions.rkt")

(define tests
  (test-suite
   "listmap, listfilter, listfoldl, and listfoldr"
   (test-case "listmap handles an empty list"
     (check-equal? (listmap add1 empty) empty))
   (test-case "listmap transforms each element in order"
     (check-equal? (listmap add1 '(3 1 3 2)) '(4 2 4 3)))
   (test-case "listmap can change element types"
     (check-equal? (listmap number->string '(2 5)) '("2" "5")))
   (test-case "listfilter handles an empty list"
     (check-equal? (listfilter even? empty) empty))
   (test-case "listfilter preserves order and duplicates"
     (check-equal? (listfilter even? '(3 4 1 2 4)) '(4 2 4)))
   (test-case "listfilter can retain every element"
     (check-equal? (listfilter even? '(4 2 6)) '(4 2 6)))
   (test-case "listfilter can reject every element"
     (check-equal? (listfilter even? '(1 3 5)) empty))
   (test-case "listfoldl returns the base for an empty list"
     (check-equal? (listfoldl + 10 empty) 10))
   (test-case "listfoldr returns the base for an empty list"
     (check-equal? (listfoldr + 10 empty) 10))
   (test-case "listfoldl combines elements from left to right"
     (check-equal? (listfoldl cons '(end) '(1 2 3)) '(3 2 1 end)))
   (test-case "listfoldr combines elements from right to left"
     (check-equal? (listfoldr cons '(end) '(1 2 3)) '(1 2 3 end)))))

(void (run-tests tests))
