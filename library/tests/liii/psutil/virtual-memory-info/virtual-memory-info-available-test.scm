;; virtual-memory-info-available
;; 读取 virtual-memory-info 记录的可用物理内存字节数。
;;
;; 语法
;; ----
;; (virtual-memory-info-available info)
;;
;; 参数
;; ----
;; info : virtual-memory-info?
;; 要读取的物理内存信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 可用物理内存字节数，为非负精确整数，不大于 total。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 virtual-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (virtual-memory)) (available (virtual-memory-info-available info)))
  (check-true (integer? available))
  (check-true (exact? available))
  (check-true (>= available 0))
  (check-true (<= available (virtual-memory-info-total info)))
) ;let*

(check-catch 'type-error (virtual-memory-info-available '()))
(check-catch 'type-error (virtual-memory-info-available #f))

(check-report)
