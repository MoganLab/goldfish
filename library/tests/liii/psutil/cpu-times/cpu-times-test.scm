;; cpu-times
;; 创建进程 CPU 累计时间记录。
;;
;; 语法
;; ----
;; (cpu-times user system [children-user] [children-system])
;;
;; 参数
;; ----
;; user : real?
;;   用户态累计 CPU 时间（秒）。
;; system : real?
;;   内核态累计 CPU 时间（秒）。
;; children-user : real?（默认 0）
;;   已回收子进程的用户态累计 CPU 时间（秒），平台不可得时为 0。
;; children-system : real?（默认 0）
;;   已回收子进程的内核态累计 CPU 时间（秒），平台不可得时为 0。
;;
;; 返回值
;; ----
;; cpu-times?
;;   新创建的 CPU 时间记录，各字段通过 cpu-times-* 访问器读取。
;;
;; 说明
;; ----
;; process-cpu-times 内部使用本构造器创建记录；
;; 直接构造主要用于测试与序列化场景。

(import (liii check) (liii psutil cpu-times))

(check-set-mode! 'report-failed)

;; 1. 四字段构造

(define times (cpu-times 1.5 0.25 2.0 0.5))
(check-true (cpu-times? times))
(check (cpu-times-user times) => 1.5)
(check (cpu-times-system times) => 0.25)
(check (cpu-times-children-user times) => 2.0)
(check (cpu-times-children-system times) => 0.5)

;; 2. 省略 children 字段时默认 0

(define times2 (cpu-times 1.0 2.0))
(check-true (cpu-times? times2))
(check (cpu-times-children-user times2) => 0)
(check (cpu-times-children-system times2) => 0)

;; 3. 关键字构造

(define times3 (cpu-times :user 3.0 :system 4.0))
(check (cpu-times-user times3) => 3.0)
(check (cpu-times-system times3) => 4.0)
(check (cpu-times-children-user times3) => 0)

(check-report)
