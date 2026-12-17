;; process-info-cpu-times
;; 读取聚合记录中的 CPU 时间记录。
;;
;; 语法
;; ----
;; (process-info-cpu-times info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; cpu-times? 或 #f
;; CPU 累计时间记录；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (cpu-times? (process-info-cpu-times (process-info))))

(check-report)
