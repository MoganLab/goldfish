;; (liii go) 实参预检 bytevector 快速放行回归测试
;;
;; 在 s7 中 bytevector 同时满足 vector?，实参预检需在 vector? 之前识别
;; bytevector? 并跳过逐元素验证，否则会对 1 MiB 量级 bytevector 逐字节
;; 递归校验，带来约 160ms 的分配与 CPU 开销。本测试以宽松超时阈值约束
;; 预检耗时，并验证 bytevector 内容仍能正确运输到 worker。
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
;; 传给 f 的参数列表（含大块 bytevector）。
;; ch : channel
;; 结果 channel。
;; timeout-ms : integer
;; 接收结果的超时毫秒数。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme base) (scheme time) (liii check) (liii go))

(check-set-mode! 'report-failed)

(define ch (make-chan 16))

;; 1. 1 MiB bytevector 提交预检不应显著耗时：投递全程需在 2 秒内完成。
;;    若 bytevector 被误当作普通 vector 逐字节校验，本断言将超时失败。
(define big-bv (make-bytevector 1048576 170))
(bytevector-u8-set! big-bv 0 1)
(bytevector-u8-set! big-bv 1048575 255)

(define t0 (current-jiffy))
(spawn-task (lambda (b) (bytevector-u8-ref b 0)) (list big-bv) ch)
(check (task-result-recv! ch 2000) => 1)
(define t1 (current-jiffy))
(define elapsed-ms
  (inexact->exact (round (* 1000.0 (/ (- t1 t0) (jiffies-per-second))))))
;; 逐字节递归校验约需 160ms 以上，此处上限设为 100ms 以捕获回退。
(check (< elapsed-ms 100) => #t)

;; 2. bytevector 嵌入向量作为实参时，向量层仍需校验，但 bytevector
;;    本身跳过逐字节递归。
(define mixed (vector (bytevector 1 2 3) 4))
(spawn-task (lambda (x) (vector-ref x 1)) (list mixed) ch)
(check (task-result-recv! ch 10000) => 4)

;; 3. 共享同一 bytevector 的复合结构仍能正确运输
(define shared-bv (bytevector 7 8 9))
(spawn-task (lambda (x) (bytevector-u8-ref (cadr x) 0)) (list (list shared-bv shared-bv)) ch)
(check (task-result-recv! ch 10000) => 7)

(check-report)
