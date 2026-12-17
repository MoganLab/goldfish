;; virtual-memory-info-used
;; 读取 virtual-memory-info 记录的已用物理内存字节数。
;;
;; 语法
;; ----
;; (virtual-memory-info-used info)
;;
;; 参数
;; ----
;; info : virtual-memory-info?
;; 要读取的物理内存信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 已用物理内存字节数，为非负精确整数。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 virtual-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (virtual-memory)) (used (virtual-memory-info-used info)))
  (check-true (integer? used))
  (check-true (exact? used))
  (check-true (>= used 0))
) ;let*

(check-catch 'type-error (virtual-memory-info-used '()))
(check-catch 'type-error (virtual-memory-info-used #f))

(check-report)
