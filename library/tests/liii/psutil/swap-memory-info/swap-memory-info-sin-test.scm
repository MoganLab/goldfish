;; swap-memory-info-sin
;; 读取 swap-memory-info 记录的自启动以来累计换入字节数。
;;
;; 语法
;; ----
;; (swap-memory-info-sin info)
;;
;; 参数
;; ----
;; info : swap-memory-info?
;; 要读取的交换分区信息记录。
;;
;; 返回值
;; ----
;; exact-integer?
;; 自启动以来累计换入字节数，为非负精确整数；Windows 上恒为 0。
;;
;; 错误处理
;; ----
;; type-error
;; info 不是 swap-memory-info 记录时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let* ((info (swap-memory)) (sin (swap-memory-info-sin info)))
  (check-true (integer? sin))
  (check-true (exact? sin))
  (check-true (>= sin 0))
) ;let*

(check-catch 'type-error (swap-memory-info-sin '()))
(check-catch 'type-error (swap-memory-info-sin #f))

(check-report)
