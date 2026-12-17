;; disk-usage-info-used
;; 读取 disk-usage-info 记录的已用磁盘字节数。
;;
;; 语法
;; ----
;; (disk-usage-info-used info)
;;
;; 参数
;; ----
;; info : disk-usage-info?
;; 要读取的磁盘使用信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 已用磁盘字节数，为非负精确整数，不大于 total。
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

(let* ((info (disk-usage (car (command-line)))) (used (disk-usage-info-used info)))
  (check-true (integer? used))
  (check-true (exact? used))
  (check-true (>= used 0))
  (check-true (<= used (disk-usage-info-total info)))
) ;let*

(check-catch 'type-error (disk-usage-info-used '()))
(check-catch 'type-error (disk-usage-info-used #f))

(check-report)
