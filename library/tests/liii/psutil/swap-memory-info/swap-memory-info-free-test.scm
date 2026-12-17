;; swap-memory-info-free
;; 读取 swap-memory-info 记录的空闲交换分区字节数。
;;
;; 语法
;; ----
;; (swap-memory-info-free info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 空闲交换分区字节数，为非负精确整数，不大于 total。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (free (swap-memory-info-free info)))
  (check-true (integer? free))
  (check-true (exact? free))
  (check-true (>= free 0))
  (check-true (<= free (swap-memory-info-total info)))
) ;let*

(check-catch 'type-error (swap-memory-info-free '()))
(check-catch 'type-error (swap-memory-info-free #f))

(check-report)
