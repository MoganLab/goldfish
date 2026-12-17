;; process-info-status
;; 读取聚合记录中的进程状态。
;;
;; 语法
;; ----
;; (process-info-status info)
;;
;; 参数
;; ----
;; info : process-info?
;; process-info 聚合记录。
;;
;; 返回值
;; ----
;; symbol? 或 #f
;; 状态符号（running/sleeping/stopped/zombie/idle）；
;; 采集时进程已退出则为 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true
  (and (memq (process-info-status (process-info))
         '(running sleeping stopped zombie idle)
       ) ;memq
    #t
  ) ;and
) ;check-true

(check-report)
