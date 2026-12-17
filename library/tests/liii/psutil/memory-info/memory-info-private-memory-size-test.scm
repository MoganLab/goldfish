;; memory-info-private-memory-size
;; 读取内存信息记录中的私有内存字节数。
;;
;; 语法
;; ----
;; (memory-info-private-memory-size info)
;;
;; 参数
;; ----
;; info : memory-info?
;; 内存信息记录。
;;
;; 返回值
;; ----
;; exact-integer? 或 #f
;; 私有内存字节数（Linux 为 Private_Clean + Private_Dirty，
;; Windows 为 PrivateUsage）；macOS 不可得，为 #f。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

(check (memory-info-private-memory-size (memory-info 1024 2048 512 256 128))
  =>
  128
) ;check
(check (memory-info-private-memory-size (memory-info 1024 2048)) => #f)

;; 实查当前进程：Linux/Windows 为正整数，macOS 为 #f
(let ((priv (memory-info-private-memory-size (process-memory-info))))
  (if (os-macos?)
    (check priv => #f)
    (check-true (and (integer? priv) (> priv 0)))
  ) ;if
) ;let

(check-report)
