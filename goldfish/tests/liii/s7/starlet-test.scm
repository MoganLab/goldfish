;; (*s7*)
;; S7 的内部参数与环境对象。
;;
;; 语法
;; ----
;; (*s7*)
;;
;; 参数
;; ----
;; 无参数；通过 `(*s7* field)` 读取字段，通过 `(set! (*s7* field) value)` 设置字段。
;;
;; 返回值
;; ----
;; let?
;; S7 的运行时参数与环境对象，字段名通过符号给出。

(import (liii check) (scheme base))

(check-set-mode! 'report-failed)

(check (let ((orig (*s7* 'safety)))
         (set! (*s7* 'safety) 1)
         (let ((now (*s7* 'safety)))
           (set! (*s7* 'safety) orig)
           now))
       => 1)

(check (and (number? (*s7* 'heap-size))
            (> (*s7* 'heap-size) 0))
       => #t)

(check (catch #t
         (lambda () (set! (*s7* 'version) "nope"))
         (lambda args 'immutable-error))
       => 'immutable-error)

(check (undefined? (*s7* 'not-a-starlet-field)) => #t)

(check (number? (*s7* 'stack-size)) => #t)

(check-report)
