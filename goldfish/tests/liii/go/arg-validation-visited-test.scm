;; (liii go) 实参预检 visited 哈希表回归测试
;;
;; 覆盖大列表重复提交、超大列表提交与环形结构的预检性能与正确性，
;; 防止 visited 哈希函数退化导致 O(n^2) 碰撞扫描或崩溃。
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

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(define ch (make-chan 16))

;; 1. 大列表顺序重复提交（每次 make-list 都是不同身份的新列表）
(for-each
  (lambda (n)
    (spawn-task (lambda (xs) (length xs)) (list (make-list n 1)) ch)
    (check (task-result-recv! ch 10000) => n))
  '(4000 8000 16000 32000))

;; 2. 单个超大列表快速通过预检
(spawn-task (lambda (xs) (list-ref xs 31999)) (list (make-list 32000 'leaf)) ch)
(check (task-result-recv! ch 10000) => 'leaf)

;; 3. 环形 pair 与环形 vector 作为实参不会导致预检死循环
(define cyc (list 1 2 3))
(set-cdr! (cddr cyc) cyc)
(spawn-task (lambda (xs) (car xs)) (list cyc) ch)
(check (task-result-recv! ch 10000) => 1)

(define v (vector 42 #f))
(vector-set! v 1 v)
(spawn-task (lambda (x) (vector-ref x 0)) (list v) ch)
(check (task-result-recv! ch 10000) => 42)

(check-report)
