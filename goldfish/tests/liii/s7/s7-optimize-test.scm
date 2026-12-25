;; s7-optimize
;; S7 内置的代码优化与调试辅助函数。
;;
;; 语法
;; ----
;; (s7-optimize body)
;;
;; 参数
;; ----
;; body : list?
;; 待优化的表达式列表（函数体），按顺序执行并返回最后一个表达式的值。
;;
;; 返回值
;; ----
;; any?
;; 当优化器能够生成特化代码时，返回执行该优化代码的结果；
;; 当参数不是列表、无法特化或开启调试时，返回 #<undefined>。
;;
;; 说明
;; ----
;; s7-optimize 是 S7 底层代码优化器与调试辅助接口。
;; 本测试同时覆盖 S7 常规执行路径（for-each / map / sort! / do / 尾递归）
;; 对优化器的间接调用，确保优化器内部重构不静默丢失快路径。

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

(define s7-opt-test-counter 0)

(check (procedure? s7-optimize) => #t)

;; ---- 参数与回退行为 ----

(check (undefined? (s7-optimize 42)) => #t)
(check (undefined? (s7-optimize 'hello)) => #t)
(check (undefined? (s7-optimize '())) => #t)
(check (undefined? (s7-optimize '(hello))) => #t)
(check
  (undefined? (s7-optimize '((unbound-s7-opt-var-xyz 1))))
  =>
  #t
) ;check
(check
  (undefined?
    (s7-optimize '((lambda (x) x)))
  ) ;undefined?
  =>
  #t
) ;check

;; ---- Integer 特化 ----

(check (s7-optimize '((+ 1 2))) => 3)
(check (s7-optimize '((- 10 3))) => 7)
(check (s7-optimize '((* 6 7))) => 42)
(check (s7-optimize '((quotient 10 3))) => 3)
(check (s7-optimize '((remainder 10 3))) => 1)
(check (modulo 10 3) => 1)
(check
  (s7-optimize '((+ 3 (* 4 5))))
  =>
  23
) ;check
(check (s7-optimize '((+ -10 25))) => 15)

;; ---- Float 特化 ----

(check (s7-optimize '((+ 1.25 2.5))) => 3.75)
(check (s7-optimize '((* 2.0 3.5))) => 7.0)
(check (s7-optimize '((sqrt 9.0))) => 3.0)
(check (s7-optimize '((abs -2.5))) => 2.5)
(check (s7-optimize '((+ 1 2.5))) => 3.5)

;; ---- Boolean 与比较特化 ----

(check (s7-optimize '((< 3 4))) => #t)
(check (s7-optimize '((< 4 2))) => #f)
(check (s7-optimize '((= 5 5))) => #t)
(check (s7-optimize '((zero? 0))) => #t)
(check (s7-optimize '((not #f))) => #t)
(check (s7-optimize '((not #t))) => #f)

;; 副作用顺序与短路求值
(set! s7-opt-test-counter 0)
(check
  (s7-optimize '((begin (set! s7-opt-test-counter 1) (+ s7-opt-test-counter 41))))
  =>
  42
) ;check
(check s7-opt-test-counter => 1)

(set! s7-opt-test-counter 0)
(let ((r1
        (s7-optimize '((and #f (set! s7-opt-test-counter 99))))
      ) ;r1
      (r2
        (s7-optimize '((or #t (set! s7-opt-test-counter 99))))
      ) ;r2
     ) ;
  (check r1 => #f)
  (check r2 => #t)
  (check s7-opt-test-counter => 0)
) ;let

;; ---- Cell / 对象特化 ----

(check (s7-optimize '((cons 1 2))) => '(1 . 2))
(check
  (s7-optimize '((car (cons 1 2))))
  =>
  1
) ;check
(check
  (s7-optimize '((cdr (cons 1 2))))
  =>
  2
) ;check
(check
  (s7-optimize '((list-ref (list 10 20 30) 1)))
  =>
  20
) ;check
(check
  (s7-optimize '((vector-ref (vector 10 20 30) 2)))
  =>
  30
) ;check
(check (s7-optimize '((string-ref "abcd" 1))) => #\b)
(check (s7-optimize '((string-length "abcd"))) => 4)
(check (s7-optimize '((string-append "ab" "cd"))) => "abcd")
(check
  (s7-optimize '((length (list 1 2 3))))
  =>
  3
) ;check

;; ---- 语法特化 ----

(check
  (s7-optimize '((if (< 2 3) 10 20)))
  =>
  10
) ;check
(check
  (s7-optimize '((if (< 5 3) 10 20)))
  =>
  20
) ;check
(check (s7-optimize '((when #t 42))) => 42)
(check (s7-optimize '((unless #f 42))) => 42)
(check
  (s7-optimize
    '((cond ((< 1 0) 1) (else 2)))
  ) ;s7-optimize
  =>
  2
) ;check
(check
  (s7-optimize
    '((case 2 ((1) 'a) ((2) 'b)))
  ) ;s7-optimize
  =>
  'b
) ;check
(check (s7-optimize '('hello)) => 'hello)

;; ---- 同一表达式重复优化（验证 no_*_opt 标志状态稳定） ----

(let ((expr '((+ 40 2))))
  (check (s7-optimize expr) => 42)
  (check (s7-optimize expr) => 42)
  (check (s7-optimize expr) => 42)
) ;let

;; ---- 间接路径：for-each / map / sort! / do / 尾递归 ----

(let ((sum 0))
  (for-each (lambda (x) (set! sum (+ sum x))) '(1 2 3 4 5 6 7 8 9 10))
  (check sum => 55)
) ;let

(let ((acc '()))
  (for-each
    (lambda (x) (when (even? x) (set! acc (cons (* x x) acc))))
    '(1 2 3 4 5 6)
  ) ;for-each
  (check (reverse acc) => '(4 16 36))
) ;let

(check
  (map (lambda (x) (+ (* x x) 1)) '(1 2 3 4))
  =>
  '(2 5 10 17)
) ;check

(let ((lst '(5 1 4 2 3)))
  (sort! lst <)
  (check lst => '(1 2 3 4 5))
) ;let

(let ((v (vector 5 1 4 2 3)))
  (sort! v <)
  (check (vector->list v) => '(1 2 3 4 5))
) ;let

(let ((sum (do ((i 0 (+ i 1)) (s 0 (+ s i))) ((= i 1000) s))))
  (check sum => 499500)
) ;let

(let ((fsum (do ((i 0.0 (+ i 1.0)) (s 0.0 (+ s i))) ((>= i 1000.0) s))))
  (check fsum => 499500.0)
) ;let

(check
  (let loop
    ((n 1000) (acc 0))
    (if (= n 0) acc (loop (- n 1) (+ acc n)))
  ) ;let
  =>
  500500
) ;check

(check-report)
