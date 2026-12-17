;; process-info-ppid
;; 读取聚合记录中的父进程号。
;;
;; 语法
;; ----
;; (process-info-ppid info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; exact-integer? 或 #f
;; 父进程号；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check (process-info-ppid (process-info)) => (process-ppid))

(check-report)
