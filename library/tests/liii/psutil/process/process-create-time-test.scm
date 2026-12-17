;; process-create-time
;; 查询进程的创建时刻。
;;
;; 语法
;; ----
;; (process-create-time)
;; (process-create-time pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; real?
;; 进程创建时刻，表示为 Unix Epoch 秒数，与 boot-time 同一时间基准。
;;
;; 说明
;; ----
;; PID 会被操作系统回收复用：长期持有 pid 时，应同时比对 create-time
;; 以确认目标仍是同一个进程。
;;
;; 错误处理
;; ----
;; type-error
;; pid 不是精确整数时抛出。
;;
;; value-error
;; pid 不是正整数时抛出。
;;
;; process-not-found-error
;; 进程不存在时抛出。

(import (liii check)
        (liii os)
        (liii psutil))

(check-set-mode! 'report-failed)

(let ((created (process-create-time (getpid))))
  (check-true (real? created))
  ;; 进程创建时刻不早于系统启动时刻
  (check-true (>= created (boot-time)))
  (check-true (> created 0)))

;; 省略 pid 时查询当前进程
(check-true (real? (process-create-time)))

(for-each
  (lambda (pid)
    (check-catch 'type-error (process-create-time pid)))
  (list "1" 1.0 #t #f 'pid))
(check-catch 'value-error (process-create-time 0))
(check-catch 'value-error (process-create-time -1))
(check-catch 'process-not-found-error (process-create-time 999999))

(check-report)
