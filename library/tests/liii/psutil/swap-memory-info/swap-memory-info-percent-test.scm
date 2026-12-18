;; swap-memory-info-percent
;; 读取 swap-memory-info 记录的占用百分比。
;;
;; 语法
;; ----
;; (swap-memory-info-percent info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; inexact-real?
;; 占用百分比（0–100）：used / total * 100，total 为 0 时为 0。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (percent (swap-memory-info-percent info)))
  (check-true (real? percent))
  (check-true (inexact? percent))
  (check-true (>= percent 0.0))
  (check-true (<= percent 100.0))
) ;let*

(check-catch 'type-error (swap-memory-info-percent '()))
(check-catch 'type-error (swap-memory-info-percent #f))

(check-report)
