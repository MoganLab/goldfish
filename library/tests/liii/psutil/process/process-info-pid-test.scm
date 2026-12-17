;; process-info-pid
;; 读取聚合记录中的进程号。
;;
;; 语法
;; ----
;; (process-info-pid info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 采集时的进程号。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

(check (process-info-pid (process-info)) => (getpid))
(check (process-info-pid (process-info (getpid))) => (getpid))

(check-report)
