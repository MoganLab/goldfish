;; memory-info-shared-memory-size
;; 读取内存信息记录中的共享内存字节数。
;;
;; 语法
;; ----
;; (memory-info-shared-memory-size info)
;;
;; 参数
;; ----
;; info : memory-info?
;; 内存信息记录。
;;
;; 返回值
;; ----
;; exact-integer? 或 #f
;; 共享（文件映射）内存字节数；仅 Linux 可得，其他平台为 #f。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

(check (memory-info-shared-memory-size (memory-info 1024 2048 512 256 128))
  =>
  256
) ;check
(check (memory-info-shared-memory-size (memory-info 1024 2048)) => #f)

;; 实查当前进程：Linux 为非负整数，其他平台为 #f
(let ((shared (memory-info-shared-memory-size (process-memory-info))))
  (if (os-linux?)
    (check-true (and (integer? shared) (>= shared 0)))
    (check shared => #f)
  ) ;if
) ;let

(check-report)
