;; process-ppid
;; 查询进程的父进程号。
;;
;; 语法
;; ----
;; (process-ppid)
;; (process-ppid pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; exact-integer?
;; 父进程 PID；父进程已不存在时可能为 0。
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

(let ((ppid (process-ppid (getpid))))
  (check-true (exact-integer? ppid))
  (check-true (>= ppid 0)))

;; 省略 pid 时查询当前进程
(check-true (exact-integer? (process-ppid)))

(for-each
  (lambda (pid)
    (check-catch 'type-error (process-ppid pid)))
  (list "1" 1.0 #t #f 'pid))
(check-catch 'value-error (process-ppid 0))
(check-catch 'value-error (process-ppid -1))
(check-catch 'process-not-found-error (process-ppid 999999))

(check-report)
