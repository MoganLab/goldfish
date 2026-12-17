;; process-info-num-threads
;; 读取聚合记录中的线程数。
;;
;; 语法
;; ----
;; (process-info-num-threads info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; exact-integer? 或 #f
;; 线程数（>= 1）；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (>= (process-info-num-threads (process-info)) 1))

(check-report)
