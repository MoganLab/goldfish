;; cpu-times-user
;; 读取 CPU 时间记录的用户态累计时间。
;;
;; 语法
;; ----
;; (cpu-times-user times)
;;
;; 参数
;; ----
;; times : cpu-times?
;; CPU 时间记录。
;;
;; 返回值
;; ----
;; real?
;; 用户态累计 CPU 时间（秒）。

(import (liii check) (liii psutil cpu-times))

(check-set-mode! 'report-failed)

(check (cpu-times-user (cpu-times 1.5 0.25)) => 1.5)
(check (cpu-times-user (cpu-times 0.0 0.0 1.0 2.0)) => 0.0)

(check-report)
