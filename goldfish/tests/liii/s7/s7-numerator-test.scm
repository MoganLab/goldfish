;; s7-numerator
;; S7 内置的分子函数，只接受精确有理数/整数，返回精确整数。
;;
;; 语法
;; ----
;; (s7-numerator q)
;;
;; 参数
;; ----
;; q : rational?
;; 精确有理数或整数。
;;
;; 返回值
;; ----
;; integer?
;; 返回有理数的分子部分。
;;
;; 说明
;; ----
;; 1. 与 `numerator` 的区别：`numerator` 对非精确实数先精确化再取分子，最后以 inexact 还原
;;    （(numerator 5.5) => 11.0）；`s7-numerator` 只接受精确有理数/整数，对非精确实数直接抛 type-error。
;; 2. 对于整数返回自身。
;; 3. `s7-numerator` 不做 R7RS 的参数检查，非有理数参数会抛出 S7 原生错误。
;;
;; 选择建议：常规代码用 `numerator`；确认参数精确且只追求 S7 原生性能时用 `s7-numerator`。
;;
;; 参见: gf doc scheme/base "numerator"

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

(check (s7-numerator 5) => 5)
(check (s7-numerator (/ 6 4)) => 3)
(check (s7-numerator -3/7) => -3)
(check (s7-numerator 0) => 0)
(check (s7-numerator 1/2) => 1)

(check-catch 'type-error (s7-numerator 5.5))
(check-catch 'type-error (s7-numerator 'a))

(check-report)
