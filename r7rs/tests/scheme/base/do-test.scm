;; do
;; 迭代循环构造。
;;
;;
;; 语法
;; ----
;; (do ((var init step) ...) (test-expr result) body ...)
;;
;; 参数
;; ----
;; var : symbol
;; 循环变量名。
;;
;; init : any
;; 循环变量初始值。
;;
;; step : any
;; 每次迭代后更新循环变量的表达式。
;;
;; test-expr : boolean expression
;; 测试表达式，为真时退出循环。
;;
;; result : any
;; 循环结束时返回的值。
;;
;; body ... : any
;; 循环体，每次迭代执行（除非 test-expr 为真）。
;;
;; 返回值
;; ----
;; any
;; 返回 result 表达式的结果。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 基础测试 - 简单计数
(check
  (do ((i 0 (+ i 1)))
    ((= i 5) i)
  ) ;do
  =>
  5
) ;check
;; 累加计算
(check
  (do ((i 0 (+ i 1)) (sum 0 (+ sum i)))
    ((= i 5) sum)
  ) ;do
  =>
  10
) ;check
;; 手动更新循环变量
(check (do ((i 0)) ((= i 5) i) (set! i (+ i 1))) => 5)
;; 使用循环体 - 填充向量
(check
  (let ((vec (make-vector 5)))
    (do ((i 0 (+ i 1)))
      ((= i 5) vec)
      (vector-set! vec i i)
    ) ;do
  ) ;let
  =>
  #(0 1 2 3 4)
) ;check
;; 多变量迭代
(check
  (do ((i 0 (+ i 1)) (j 10 (- j 1)))
    ((= i 5) (list i j))
  ) ;do
  =>
  '(5 5)
) ;check
;; 嵌套 do
(check
  (do ((i 0 (+ i 1)))
    ((= i 3) i)
    (do ((j 0 (+ j 1)))
      ((= j 2))
    ) ;do
  ) ;do
  =>
  3
) ;check
;; 空循环体
(check
  (do ((i 0 (+ i 1)))
    ((= i 0) 'done)
  ) ;do
  =>
  'done
) ;check
;; 回归测试：含 do 的函数在循环闭包中被反复调用后，再优化另一个 let 内的嵌套 do，不得误报 duplicate identifier

(define (outer-do-helper i j)
  (let ()
    (do ((k 0 #f))
      (0 #f)
    ) ;do
  ) ;let
) ;define

(define (nested-do-in-let iclass ii jj kk)
  (let ()
    (do ((i 0 (+ i 1)))
      ((> i ii))
      (do ((j 0 (+ j 1)))
        ((> j jj))
        (do ((k 0 (+ k 1)))
          ((> k ii))
          0
        ) ;do
      ) ;do
    ) ;do
    0
  ) ;let
) ;define

(define (run-nested-do size)
  (nested-do-in-let 3 1 1 1)
  (let ((m 0))
    (cond ((outer-do-helper 0 m) #f)
          (#f)
    ) ;cond
    #f
  ) ;let
) ;define

(define (run-nested-do-benchmark)
  (run-nested-do-loop "p" 1000 (lambda () (run-nested-do 511)) (lambda (r) 2005))
) ;define

(define (run-nested-do-loop name count thunk ok?)
  (let loop
    ((i 0) (result #f))
    (cond ((< i count) (loop (+ i 1) (thunk)))
          (else result)
    ) ;cond
  ) ;let
) ;define

(run-nested-do-benchmark)

(check (nested-do-in-let 3 1 1 1) => 0)

(check-report)
