;; process-info-exe
;; 读取聚合记录中的可执行文件路径。
;;
;; 语法
;; ----
;; (process-info-exe info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; string? 或 #f
;; 可执行文件路径；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check (process-info-exe (process-info)) => (process-exe))

(check-report)
