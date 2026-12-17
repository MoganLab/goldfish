;; cpu-times-children-system
;; 读取 CPU 时间记录中已回收子进程的内核态累计时间。
;;
;; 语法
;; ----
;; (cpu-times-children-system times)
;;
;; 参数
;; ----
;; times : cpu-times?
;; CPU 时间记录。
;;
;; 返回值
;; ----
;; real?
;; 已回收子进程的内核态累计 CPU 时间（秒）；
;; macOS/Windows 不提供该数据，process-cpu-times 返回的记录中为 0。

(import (liii check) (liii psutil cpu-times))

(check-set-mode! 'report-failed)

(check (cpu-times-children-system (cpu-times 1.0 2.0 3.5 4.5)) => 4.5)
(check (cpu-times-children-system (cpu-times 1.0 2.0)) => 0)

(check-report)
