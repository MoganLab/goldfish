;; process-name
;; 查询进程名。
;;
;; 语法
;; ----
;; (process-name)
;; (process-name pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; string?
;; 进程名（不含目录，Windows 上为映像文件名）。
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
;;
;; permission-denied-error
;; 进程存在但当前用户无权限查询时抛出。

(import (liii check)
        (liii os)
        (liii psutil))

(check-set-mode! 'report-failed)

(let ((name (process-name (getpid))))
  (check-true (string? name))
  (check-true (> (string-length name) 0)))

;; 省略 pid 时查询当前进程
(check-true (string? (process-name)))

(for-each
  (lambda (pid)
    (check-catch 'type-error (process-name pid)))
  (list "1" 1.0 #t #f 'pid))
(check-catch 'value-error (process-name 0))
(check-catch 'value-error (process-name -1))
(check-catch 'process-not-found-error (process-name 999999))

(check-report)
