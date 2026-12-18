;; swap-memory-info-sout
;; 读取 swap-memory-info 记录的自启动以来累计换出字节数。
;;
;; 语法
;; ----
;; (swap-memory-info-sout info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 自启动以来累计换出字节数，为非负精确整数；Windows 上恒为 0。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (sout (swap-memory-info-sout info)))
  (check-true (integer? sout))
  (check-true (exact? sout))
  (check-true (>= sout 0))
) ;let*

(check-catch 'type-error (swap-memory-info-sout '()))
(check-catch 'type-error (swap-memory-info-sout #f))

(check-report)
