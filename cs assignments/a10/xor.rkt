#lang lazy
(lambda (a b) ((a ((b (lambda (yes) (lambda (no) no))) (lambda (yes) (lambda (no) yes)))) b))