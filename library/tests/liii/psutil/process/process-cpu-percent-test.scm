;; process-cpu-percent
;; 查询进程两次采样之间的 CPU 占用百分比。
;;
;; 语法
;; ----
;; (process-cpu-percent)
;; (process-cpu-percent pid)
;; (process-cpu-percent pid interval)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;; interval : real? 或 #f（默认 #f）
;; 采样前等待的秒数；#f 或 0 表示非阻塞（立即再采一次）。
;;
;; 返回值
;; ----
;; real?
;; 自上次对该 pid 采样以来的平均 CPU 占用百分比，单核为 100，
;; 多核并行可超过 100。首次调用无历史采样点，返回 0.0。
;;
;; 说明
;; ----
;; 采样点按 pid 记录在模块内部；PID 被复用时结果可能失真，
;; 可配合 process-create-time 校验。
;;
;; 错误处理
;; ----
;; type-error
;; pid 不是精确整数，或 interval 不是非负实数/#f 时抛出。
;;
;; value-error
;; pid 不是正整数时抛出。
;;
;; process-not-found-error
;; 进程不存在时抛出。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

;; 首次采样返回 0.0
(check (process-cpu-percent) => 0.0)

;; 第二次采样返回非负实数

(define percent (process-cpu-percent))
(check-true (real? percent))
(check-true (>= percent 0.0))

;; 阻塞采样：interval 秒后返回非负实数

(define blocked (process-cpu-percent (getpid) 0.05))
(check-true (real? blocked))
(check-true (>= blocked 0.0))

;; interval 为 0 等价于非阻塞
(check-true (>= (process-cpu-percent (getpid) 0) 0.0))

(for-each (lambda (pid) (check-catch 'type-error (process-cpu-percent pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-cpu-percent 0))
(check-catch 'value-error (process-cpu-percent -1))
(check-catch 'process-not-found-error (process-cpu-percent 999999))
(for-each
  (lambda (interval)
    (check-catch 'type-error (process-cpu-percent (getpid) interval))
  ) ;lambda
  (list "0.1" -1 #t 'soon)
) ;for-each

(check-report)
