#lang racket
(provide uncurried-eval)

(struct closure (parameter body env))

(define (curry-expr expr)
  (cond
    [(symbol? expr) expr]
    [(memq (first expr) '(λ lambda))
     (foldr (lambda (parameter body) (list 'λ (list parameter) body))
            (curry-expr (third expr)) (second expr))]
    [else
     (foldl (lambda (argument operator) (list operator (curry-expr argument)))
            (curry-expr (first expr)) (rest expr))]))

(define (interpret expr env)
  (cond
    [(symbol? expr)
     (define binding (assq expr env))
     (if binding ((cdr binding)) expr)]
    [(eq? (first expr) 'λ)
     (closure (first (second expr)) (third expr) env)]
    [else
     (define fn (interpret (first expr) env))
     (define (argument) (interpret (second expr) env))
     (interpret (closure-body fn)
                (cons (cons (closure-parameter fn) argument) (closure-env fn)))]))

(define (uncurried-eval sexp)
  (interpret (curry-expr sexp) '()))