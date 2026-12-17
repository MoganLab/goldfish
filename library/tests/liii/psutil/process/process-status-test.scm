;; process-status
;; 查询进程状态。
;;
;; 语法
;; ----
;; (process-status)
;; (process-status pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; symbol?
;; 统一的状态符号，取值对齐 psutil 语义：
;; running（运行中）、sleeping（睡眠）、stopped（被停止）、
;; zombie（僵尸）、idle（空闲内核线程）。
;; Windows 无僵尸进程与作业控制，进程存在即返回 running。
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

(define (known-status? status)
  (and (memq status '(running sleeping stopped zombie idle)) #t))

(check-true (known-status? (process-status (getpid))))

;; 省略 pid 时查询当前进程
(check-true (known-status? (process-status)))

(for-each
  (lambda (pid)
    (check-catch 'type-error (process-status pid)))
  (list "1" 1.0 #t #f 'pid))
(check-catch 'value-error (process-status 0))
(check-catch 'value-error (process-status -1))
(check-catch 'process-not-found-error (process-status 999999))

(check-report)
