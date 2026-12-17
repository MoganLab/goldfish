;; cpu-count
;; 获取系统逻辑 CPU 核数。
;;
;; 语法
;; ----
;; (cpu-count)
;;
;; 参数
;; ----
;; 无
;;
;; 返回值
;; ----
;; (or exact-positive-integer? #f)
;; 逻辑 CPU 核数；平台不可得时返回 #f（与 Python psutil.cpu_count() 语义一致）。
;;
;; 说明
;; ----
;; 逻辑核数包含超线程线程，即操作系统可见的处理器数。
;; 物理核数不在本函数范围（psutil 的 cpu_count(logical=False)）。
;;
;; 错误处理
;; ----
;; 无参数，正常返回整数或 #f，不抛错。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(let ((count (cpu-count)))
  (check-true (or (and (integer? count) (exact? count) (> count 0)) (not count)))
  ;; 真实机器至少有一个核；得 #f 也可接受（受限平台）
  (when count
    (check-true (> count 0))
  ) ;when
) ;let

;; 多次调用结果一致
(let ((c1 (cpu-count)) (c2 (cpu-count)))
  (check (eqv? c1 c2) => #t)
) ;let

(check-report)
