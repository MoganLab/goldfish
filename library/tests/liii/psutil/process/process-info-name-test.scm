;; process-info-name
;; 读取聚合记录中的进程名。
;;
;; 语法
;; ----
;; (process-info-name info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; string? 或 #f
;; 进程名（不含目录）；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check (process-info-name (process-info)) => (process-name))

(check-report)
