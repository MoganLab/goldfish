;; disk-usage-info-total
;; 读取 disk-usage-info 记录的磁盘总字节数。
;;
;; 语法
;; ----
;; (disk-usage-info-total info)
;;
;; 参数
;; ----
;; info : disk-usage-info?
;; 要读取的磁盘使用信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 磁盘总字节数，为正精确整数。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 disk-usage-info 记录时抛出。

(import (liii check)
  (liii psutil)
  (scheme process-context)
) ;import

(check-set-mode! 'report-failed)

(let* ((info (disk-usage (car (command-line)))) (total (disk-usage-info-total info)))
  (check-true (integer? total))
  (check-true (exact? total))
  (check-true (> total 0))
) ;let*

(check-catch 'type-error (disk-usage-info-total '()))
(check-catch 'type-error (disk-usage-info-total #f))

(check-report)
