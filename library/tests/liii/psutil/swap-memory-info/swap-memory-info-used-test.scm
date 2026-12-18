;; swap-memory-info-used
;; 读取 swap-memory-info 记录的已用交换分区字节数。
;;
;; 语法
;; ----
;; (swap-memory-info-used info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 已用交换分区字节数，为非负精确整数，不大于 total。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (used (swap-memory-info-used info)))
  (check-true (integer? used))
  (check-true (exact? used))
  (check-true (>= used 0))
  (check-true (<= used (swap-memory-info-total info)))
) ;let*

(check-catch 'type-error (swap-memory-info-used '()))
(check-catch 'type-error (swap-memory-info-used #f))

(check-report)
