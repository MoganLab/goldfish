;; process-info-create-time
;; 读取聚合记录中的进程创建时刻。
;;
;; 语法
;; ----
;; (process-info-create-time info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; real? 或 #f
;; 进程创建时刻（Unix Epoch 秒数）；采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (>= (process-info-create-time (process-info)) (boot-time)))

(check-report)
