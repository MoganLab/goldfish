;; disk-usage-info-free
;; 读取 disk-usage-info 记录的空闲磁盘字节数。
;;
;; 语法
;; ----
;; (disk-usage-info-free info)
;;
;; 参数
;; ----
;; info : disk-usage-info?
;; 要读取的磁盘使用信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 空闲磁盘字节数，为非负精确整数，不大于 total。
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

(let* ((info (disk-usage (car (command-line)))) (free (disk-usage-info-free info)))
  (check-true (integer? free))
  (check-true (exact? free))
  (check-true (>= free 0))
  (check-true (<= free (disk-usage-info-total info)))
) ;let*

(check-catch 'type-error (disk-usage-info-free '()))
(check-catch 'type-error (disk-usage-info-free #f))

(check-report)
