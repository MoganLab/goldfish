;; swap-memory
;; 查询系统交换分区信息，返回 swap-memory-info 记录。
;;
;; 语法
;; ----
;; (swap-memory)
;;
;; 参数
;; ----
;; 无
;;
;; 返回值
;; ----
;; swap-memory-info?
;; 交换分区信息记录，total/used/free/sin/sout 为字节（exact integer），
;; percent 为占用百分比（inexact real，0–100）：used / total * 100，
;; 与 Python psutil.swap_memory() 一致。sin/sout 为自启动以来累计换入/换出字节数，
;; Windows 上恒为 0；无交换分区的系统 total 为 0、percent 为 0。
;;
;; 错误处理
;; ----
;; os-error
;; 平台不支持或无法获取交换信息时抛出。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let ((s (swap-memory)))
  (check-true (swap-memory-info? s))
  (check-true (and (integer? (swap-memory-info-total s)) (exact? (swap-memory-info-total s)))
  ) ;check-true
  (check-true (and (integer? (swap-memory-info-used s)) (exact? (swap-memory-info-used s)))
  ) ;check-true
  (check-true (and (integer? (swap-memory-info-free s)) (exact? (swap-memory-info-free s)))
  ) ;check-true
  (check-true (and (integer? (swap-memory-info-sin s)) (exact? (swap-memory-info-sin s)))
  ) ;check-true
  (check-true (and (integer? (swap-memory-info-sout s)) (exact? (swap-memory-info-sout s)))
  ) ;check-true
  (check-true (real? (swap-memory-info-percent s)))
  (check-true (inexact? (swap-memory-info-percent s)))
  ;; used + free <= total；total 可能为 0（无交换分区）
  (check-true (<= (swap-memory-info-used s) (swap-memory-info-total s)))
  (check-true (<= (swap-memory-info-free s) (swap-memory-info-total s)))
  (check-true (and (>= (swap-memory-info-percent s) 0.0)
                (<= (swap-memory-info-percent s) 100.0)
              ) ;and
  ) ;check-true
  ;; sin/sout 为非负整数
  (check-true (>= (swap-memory-info-sin s) 0))
  (check-true (>= (swap-memory-info-sout s) 0))
) ;let

(check-report)
