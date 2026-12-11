;; s7-denominator
;; S7 内置的分母函数，只接受精确有理数/整数，返回精确正整数。
;;
;; 语法
;; ----
;; (s7-denominator q)
;;
;; 参数
;; ----
;; q : rational?
;; 精确有理数或整数。
;;
;; 返回值
;; ----
;; integer?
;; 返回有理数的分母部分，恒为正整数。
;;
;; 说明
;; ----
;; 1. 与 `denominator` 的区别：`denominator` 对非精确实数先精确化再取分母，最后以 inexact 还原
;;    （(denominator 5.5) => 2.0）；`s7-denominator` 只接受精确有理数/整数，对非精确实数直接抛 type-error。
;; 2. 对于整数返回 1。
;; 3. `s7-denominator` 不做 R7RS 的参数检查，非有理数参数会抛出 S7 原生错误。
;;
;; 选择建议：常规代码用 `denominator`；确认参数精确且只追求 S7 原生性能时用 `s7-denominator`。
;;
;; 参见: gf doc scheme/base "denominator"

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

(check (s7-denominator 5) => 1)
(check (s7-denominator (/ 6 4)) => 2)
(check (s7-denominator -3/7) => 7)
(check (s7-denominator 0) => 1)
(check (s7-denominator 1/2) => 2)

(check-catch 'type-error (s7-denominator 5.5))
(check-catch 'type-error (s7-denominator 'a))

(check-report)
