;; (liii go) 实参预检环检测与线性复杂度回归测试
;;
;; 覆盖大列表重复提交、超大列表提交与环形结构的预检性能与正确性，
;; 确保实参预检采用 O(n) 无每节点哈希的环检测算法，防止哈希退化导致 O(n^2) 耗时或死循环。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;; (task-result-recv! ch timeout-ms)
;;
;; 参数
;; ----
;; f : procedure
;; 在 worker 中执行的过程。
;; args : list
;; 传给 f 的参数列表（含大列表与环形结构）。
;; ch : channel
;; 结果 channel。
;; timeout-ms : integer
;; 接收结果的超时毫秒数。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme time) (liii check) (liii go))

(check-set-mode! 'report-failed)

(define ch (make-chan 16))

;; 1. 大列表顺序重复提交（每次 make-list 都是不同身份的新列表）
(for-each
  (lambda (n)
    (spawn-task (lambda (xs) (length xs)) (list (make-list n 1)) ch)
    (check (task-result-recv! ch 2000) => n))
  '(4000 8000 16000 32000))

;; 2. 单个超大列表快速通过预检（紧凑的 wall-clock bound 捕获 O(n^2) 退化）
(define t0 (current-jiffy))
(spawn-task (lambda (xs) (list-ref xs 49999)) (list (make-list 50000 'leaf)) ch)
(define spawn-elapsed-ms
  (inexact->exact (round (* 1000.0 (/ (- (current-jiffy) t0) (jiffies-per-second))))))
(check (< spawn-elapsed-ms 1000) => #t)
(check (task-result-recv! ch 2000) => 'leaf)

;; 3. 环形 pair 与环形 vector 作为实参不会导致预检死循环
(define cyc (list 1 2 3))
(set-cdr! (cddr cyc) cyc)
(spawn-task (lambda (xs) (car xs)) (list cyc) ch)
(check (task-result-recv! ch 2000) => 1)

(define v (vector 42 #f))
(vector-set! v 1 v)
(spawn-task (lambda (x) (vector-ref x 0)) (list v) ch)
(check (task-result-recv! ch 2000) => 42)

(check-report)
