;; disk-usage-info-percent
;; 读取 disk-usage-info 记录的占用百分比。
;;
;; 语法
;; ----
;; (disk-usage-info-percent info)
;;
;; 参数
;; ----
;; info : disk-usage-info?
;; 要读取的磁盘使用信息记录。
;;
;; 返回值
;; ----
;; inexact-real?
;; 占用百分比（0–100）：used / total * 100。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 disk-usage-info 记录时抛出。

(import (liii check) (liii psutil) (scheme process-context))

(check-set-mode! 'report-failed)

(let* ((info (disk-usage (car (command-line))))
       (percent (disk-usage-info-percent info))
      ) ;
  (check-true (real? percent))
  (check-true (inexact? percent))
  (check-true (>= percent 0.0))
  (check-true (<= percent 100.0))
) ;let*

(check-catch 'type-error (disk-usage-info-percent '()))
(check-catch 'type-error (disk-usage-info-percent #f))

(check-report)
