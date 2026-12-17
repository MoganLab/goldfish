;; virtual-memory-info-percent
;; 读取 virtual-memory-info 记录的占用百分比。
;;
;; 语法
;; ----
;; (virtual-memory-info-percent info)
;;
;; 参数
;; ----
;; info : virtual-memory-info?
;; 要读取的物理内存信息记录。
;;
;; 返回值
;; ----
;; inexact-real?
;; 占用百分比（0–100）：(total - available) / total * 100。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 virtual-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (virtual-memory)) (percent (virtual-memory-info-percent info)))
  (check-true (real? percent))
  (check-true (inexact? percent))
  (check-true (>= percent 0.0))
  (check-true (<= percent 100.0))
) ;let*

(check-catch 'type-error (virtual-memory-info-percent '()))
(check-catch 'type-error (virtual-memory-info-percent #f))

(check-report)
