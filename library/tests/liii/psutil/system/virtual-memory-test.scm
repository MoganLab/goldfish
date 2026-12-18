;; virtual-memory
;; 查询系统物理内存信息，返回 virtual-memory-info 记录。
;;
;; 语法
;; ----
;; (virtual-memory)
;;
;; 参数
;; ----
;; 无
;;
;; 返回值
;; ----
;; virtual-memory-info?
;; 物理内存信息记录，total/available/used/free 为字节（exact integer），
;; percent 为占用百分比（inexact real，0–100）：
;; (total - available) / total * 100，与 Python psutil.virtual_memory() 一致。
;;
;; 错误处理
;; ----
;; os-error
;; 平台不支持或无法获取内存信息时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let ((m (virtual-memory)))
  (check-true (virtual-memory-info? m))
  (check-true (and (integer? (virtual-memory-info-total m))
                (exact? (virtual-memory-info-total m))
              ) ;and
  ) ;check-true
  (check-true (and (integer? (virtual-memory-info-available m))
                (exact? (virtual-memory-info-available m))
              ) ;and
  ) ;check-true
  (check-true (and (integer? (virtual-memory-info-used m))
                (exact? (virtual-memory-info-used m))
              ) ;and
  ) ;check-true
  (check-true (and (integer? (virtual-memory-info-free m))
                (exact? (virtual-memory-info-free m))
              ) ;and
  ) ;check-true
  (check-true (real? (virtual-memory-info-percent m)))
  (check-true (inexact? (virtual-memory-info-percent m)))
  ;; 物理内存总量为正
  (check-true (> (virtual-memory-info-total m) 0))
  ;; available 在 0..total 之间
  (check-true (and (>= (virtual-memory-info-available m) 0)
                (<= (virtual-memory-info-available m) (virtual-memory-info-total m))
              ) ;and
  ) ;check-true
  ;; percent 在 0..100
  (check-true (and (>= (virtual-memory-info-percent m) 0.0)
                (<= (virtual-memory-info-percent m) 100.0)
              ) ;and
  ) ;check-true
) ;let

(check-report)
