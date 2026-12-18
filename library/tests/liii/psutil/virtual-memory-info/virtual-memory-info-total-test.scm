;; virtual-memory-info-total
;; 读取 virtual-memory-info 记录的物理内存总字节数。
;;
;; 语法
;; ----
;; (virtual-memory-info-total info)
;;
;; 参数
;; ----
;; info : virtual-memory-info?
;; 要读取的物理内存信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 物理内存总字节数，为正精确整数。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 virtual-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (virtual-memory)) (total (virtual-memory-info-total info)))
  (check-true (integer? total))
  (check-true (exact? total))
  (check-true (> total 0))
) ;let*

(check-catch 'type-error (virtual-memory-info-total '()))
(check-catch 'type-error (virtual-memory-info-total #f))

(check-report)
