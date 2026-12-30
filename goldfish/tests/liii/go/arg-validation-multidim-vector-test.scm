;; (liii go) 多维向量实参预检回归测试
;;
;; 在 s7 中多维向量的 vector-length 是总元素数，而单索引 vector-ref 沿第一维
;; 取子向量（有效索引仅为维度 0 的长度）。实参预检此前统一按 vector-length
;; 做单索引 vector-ref，导致 2x2 向量在索引 2 处抛 out-of-range。
;; 本测试验证可序列化的多维向量可正常通过预检并运输到 worker，
;; 同时包含不可序列化过程的多维向量仍被预检拒绝。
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
;; 传给 f 的参数列表（含多维向量）。
;; ch : channel
;; 结果 channel。
;; timeout-ms : integer
;; 接收结果的超时毫秒数。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme base) (liii check) (liii go))

(check-set-mode! 'report-failed)

(define ch (make-chan 16))

;; 1. 可序列化的 2x2 多维向量通过预检并运输（底层 g_go-spawn 将其扁平化为一维向量）。
(define v2 (make-vector '(2 2) 1))
(vector-set! v2 1 1 99)
(spawn-task (lambda (m) (vector-ref m 3)) (list v2) ch)
(check (task-result-recv! ch 10000) => 99)

;; 2. 三维向量与 go 宏参数预检同样支持多维向量。
(define v3 (make-vector '(2 2 2) 5))
(spawn-task (lambda (m) (vector-length m)) (list v3) ch)
(check (task-result-recv! ch 10000) => 8)
(define go-ch (make-chan 1))
(define (go-vec-len m ch) (chan-send! ch (vector-length m)))
(go (go-vec-len v3 go-ch))
(check (chan-recv! go-ch 10000 #f) => 8)
(spawn-task (lambda (m) (vector-ref m 7)) (list v3) ch)
(check (task-result-recv! ch 10000) => 5)

;; 3. 嵌套在列表或普通一维向量中的多维向量也能通过预检。
(spawn-task (lambda (xs) (vector-ref (cadr xs) 3)) (list (list 0 v2)) ch)
(check (task-result-recv! ch 10000) => 99)
(spawn-task (lambda (x) (vector-ref (vector-ref x 0) 3)) (list (vector v2)) ch)
(check (task-result-recv! ch 10000) => 99)

;; 4. 多维向量中包含 procedure 仍被预检拒绝（go / spawn-task / spawn-task/source）。
(define bad (make-vector '(2 2) 1))
(vector-set! bad 1 1 (lambda (x) x))
(check-catch 'type-error (spawn-task (lambda (m) 0) (list bad) ch))
(check-catch 'type-error (go (go-vec-len bad go-ch)))
(check-catch 'type-error
  (spawn-task/source (procedure-source (lambda (m) 0)) (rootlet) (list bad) ch))

(check-report)
