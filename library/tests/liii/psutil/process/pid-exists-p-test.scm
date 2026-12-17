;; pid-exists?
;; 判断给定 PID 对应的进程当前是否存在。
;;
;; 语法
;; ----
;; (pid-exists?)
;; (pid-exists? pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要探测的进程号，省略时探测当前进程。
;;
;; 返回值
;; ----
;; boolean
;; 进程存在时返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; 对任意整数 pid 都不抛错：pid <= 0 或进程已退出（包括 Windows 上
;; 退出后句柄仍可打开的进程）一律返回 #f。
;; 进程存在但当前用户无权限查询时返回 #t。
;;
;; 错误处理
;; ----
;; type-error
;; pid 不是精确整数时抛出。

(import (liii check)
        (liii os)
        (liii psutil))

(check-set-mode! 'report-failed)

;; 当前进程必然存在
(check-true (pid-exists? (getpid)))
(check-true (pid-exists?))

;; 不存在、非法的 pid 一律返回 #f，且不抛错
(check-false (pid-exists? 999999))
(check-false (pid-exists? 0))
(check-false (pid-exists? -1))

;; 非整数 pid 报 type-error
(for-each
  (lambda (pid)
    (check-catch 'type-error (pid-exists? pid)))
  (list "1" 1.0 #t #f 'pid))

(check-report)
