;; cpu-times-system
;; 读取 CPU 时间记录的内核态累计时间。
;;
;; 语法
;; ----
;; (cpu-times-system times)
;;
;; 参数
;; ----
;; times : cpu-times?
;; CPU 时间记录。
;;
;; 返回值
;; ----
;; real?
;; 内核态累计 CPU 时间（秒）。

(import (liii check) (liii psutil cpu-times))

(check-set-mode! 'report-failed)

(check (cpu-times-system (cpu-times 1.5 0.25)) => 0.25)
(check (cpu-times-system (cpu-times 0.0 0.0 1.0 2.0)) => 0.0)

(check-report)
