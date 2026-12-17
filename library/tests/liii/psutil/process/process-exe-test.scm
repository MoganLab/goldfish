;; process-exe
;; 查询进程可执行文件的路径。
;;
;; 语法
;; ----
;; (process-exe)
;; (process-exe pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; string?
;; 可执行文件路径（Windows 上为 UTF-8 编码的完整映像路径）。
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

(let ((exe (process-exe (getpid))))
  (check-true (string? exe))
  (check-true (> (string-length exe) 0)))

;; 省略 pid 时查询当前进程
(check-true (string? (process-exe)))

(for-each
  (lambda (pid)
    (check-catch 'type-error (process-exe pid)))
  (list "1" 1.0 #t #f 'pid))
(check-catch 'value-error (process-exe 0))
(check-catch 'value-error (process-exe -1))
(check-catch 'process-not-found-error (process-exe 999999))

(check-report)
