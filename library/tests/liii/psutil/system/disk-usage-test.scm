;; disk-usage
;; 查询指定路径所在磁盘的使用信息，返回 disk-usage-info 记录。
;;
;; 语法
;; ----
;; (disk-usage path)
;;
;; 参数
;; ----
;; path : string?
;; 路径字符串（驱动器根或任意目录），磁盘用量按该路径所在文件系统统计。
;;
;; 返回值
;; ----
;; disk-usage-info?
;; 磁盘使用信息记录，total/used/free 为字节（exact integer），
;; percent 为占用百分比（inexact real，0–100）：used / total * 100，
;; 与 Python psutil.disk_usage() 一致。
;;
;; 错误处理
;; ----
;; type-error
;; path 不是字符串时抛出。
;;
;; os-error
;; 路径不存在或无法访问时抛出。

(import (liii check)
  (liii os)
  (liii psutil)
  (scheme process-context)
) ;import

(check-set-mode! 'report-failed)

;; 取当前可执行文件路径（跨平台），用它所在磁盘作为测试目标
(define (this-path)
  (car (command-line))
) ;define

(define (valid-disk? d)
  (and (disk-usage-info? d)
    (integer? (disk-usage-info-total d))
    (exact? (disk-usage-info-total d))
    (integer? (disk-usage-info-used d))
    (exact? (disk-usage-info-used d))
    (integer? (disk-usage-info-free d))
    (exact? (disk-usage-info-free d))
    (real? (disk-usage-info-percent d))
    (inexact? (disk-usage-info-percent d))
    (> (disk-usage-info-total d) 0)
    (>= (disk-usage-info-used d) 0)
    (>= (disk-usage-info-free d) 0)
    (<= (disk-usage-info-used d) (disk-usage-info-total d))
    (<= (disk-usage-info-free d) (disk-usage-info-total d))
    (<= (disk-usage-info-percent d) 100.0)
    (>= (disk-usage-info-percent d) 0.0)
  ) ;and
) ;define

(check-true (valid-disk? (disk-usage (this-path))))

;; 多次调用结果稳定（数值单调不减）
(let ((d1 (disk-usage (this-path))) (d2 (disk-usage (this-path))))
  (check-true (>= (disk-usage-info-used d2) (- (disk-usage-info-used d1) 1)))
) ;let

;; 非字符串路径报 type-error
(check-catch 'type-error (disk-usage 123))
(check-catch 'type-error (disk-usage #f))
(check-catch 'type-error (disk-usage '()))

;; 不存在的根路径报 os-error（POSIX 根下不存在的绝对路径；Windows 不存在的盘符根）
(check-catch 'os-error
  (disk-usage "/no/such/absolute/path-99999/"))

(check-report)
