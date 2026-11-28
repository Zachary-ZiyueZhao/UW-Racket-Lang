#lang racket
(require test-engine/racket-tests)
(require "scratchandwin.rkt")
(require "prize.rkt")

;; 1. 空列表
(check-expect (collect-prize empty) 'fraud)

;; 2. 非 list
(check-expect (collect-prize 123) 'fraud)

;; 3. 同一张彩票重复出现
(define a (drawcard 2))
(check-expect (collect-prize (list a a)) 'fraud)

;; 4. 彩票的 n 与 cardlist 长度不一致
(check-expect
 (collect-prize (list (drawcard 3) (drawcard 3)))
 'fraud)

;; 5. 混入伪造彩票
(check-expect
 (collect-prize (list (list 1 2) (drawcard 2)))
 'fraud)

;; 6. n = 1,边界情况
(check-expect
 (collect-prize (list (drawcard 1)))
 'prize)

;; 7. n = 2,正常情况
(define b (drawcard 2))
(define c (drawcard 2))

;; 自动重新抽卡,直到两个 secret 不同
(define (make-two-distinct)
  (if (= (first (scratch b)) (first (scratch c)))
      (local [(define d (drawcard 2))]
        (if (= (first (scratch b)) (first (scratch d)))
            (make-two-distinct)
            (list b d)))
      (list b c)))

(check-expect (collect-prize (make-two-distinct)) 'prize)

(test)