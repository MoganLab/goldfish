;; process-info-memory-info
;; 读取聚合记录中的内存信息记录。
;;
;; 语法
;; ----
;; (process-info-memory-info info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; memory-info? 或 #f
;; 内存信息记录；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (memory-info? (process-info-memory-info (process-info))))

(check-report)
