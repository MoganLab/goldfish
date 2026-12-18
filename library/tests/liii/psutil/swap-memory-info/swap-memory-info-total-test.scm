;; swap-memory-info-total
;; 读取 swap-memory-info 记录的交换分区总字节数。
;;
;; 语法
;; ----
;; (swap-memory-info-total info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 交换分区总字节数，为非负精确整数（无交换分区时为 0）。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (total (swap-memory-info-total info)))
  (check-true (integer? total))
  (check-true (exact? total))
  (check-true (>= total 0))
) ;let*

(check-catch 'type-error (swap-memory-info-total '()))
(check-catch 'type-error (swap-memory-info-total #f))

(check-report)
