#lang lazy
(require "Lambda.rkt")

(define (Xor a b) (If a (If b False True) (If b True False)))