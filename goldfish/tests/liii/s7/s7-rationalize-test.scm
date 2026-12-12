;; s7-rationalize
;; S7 内置的 rationalize 函数，返回分母最小且在容差范围内逼近 x 的有理数，结果恒为精确。
;;
;; 语法
;; ----
;; (s7-rationalize x [err])
;;
;; 参数
;; ----
;; x : real?
;; 要逼近的实数。
;;
;; err : real? (可选)
;; 容差，省略时默认为 1e-12。
;;
;; 返回值
;; ----
;; rational?
;; 返回满足 |result - x| <= err 且分母最小的有理数；结果恒为精确有理数/整数。
;;
;; 说明
;; ----
;; 1. 与 `rationalize` 的区别：`rationalize` 遵循 R7RS 6.2.6 精确性传染规则——任一参数
;;    非精确时结果非精确（(rationalize 0.5 0.1) => 0.5）；`s7-rationalize` 直接返回 S7
;;    原生结果，恒为精确（(s7-rationalize 0.5 0.1) => 1/2）。
;; 2. 支持 1 参 / 2 参两种 arity：单参时 err 取默认值 1e-12。
;; 3. `s7-rationalize` 不做 R7RS 的额外参数校验，非实数参数或参数过多会抛出 S7 原生错误。
;;
;; 选择建议：常规代码用 `rationalize`；确认需要精确结果且只追求 S7 原生语义时用 `s7-rationalize`。
;;
;; 参见: gf doc scheme/base "rationalize"

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

;; 两参形式：返回分母最小、容差内逼近 x 的精确有理数
(check (s7-rationalize 1/2 1/10) => 1/2)
(check (s7-rationalize 1/3 1/10) => 1/3)
(check (s7-rationalize 0.5 0.1) => 1/2)
(check (s7-rationalize 0.33 0.01) => 1/3)
(check (s7-rationalize 3.14159265359 0.01) => 22/7)
(check (s7-rationalize 3.14159265359 0.001) => 201/64)
(check (s7-rationalize 0.0 0.1) => 0)
(check (s7-rationalize 1.0 0.0) => 1)
(check (s7-rationalize -0.5 0.1) => -1/2)
(check (s7-rationalize 2/3 0.05) => 2/3)

;; 结果恒为精确
(check (exact? (s7-rationalize 0.5 0.1)) => #t)
(check (exact? (s7-rationalize 3.14 0.01)) => #t)

;; 单参形式：err 默认 1e-12，整数原样返回
(check (s7-rationalize 3) => 3)
(check (exact? (s7-rationalize 3)) => #t)

;; 错误处理
(check-catch 'type-error (s7-rationalize "hello" 0.1))
(check-catch 'wrong-number-of-args (s7-rationalize 3.14 0.01 0.02))

(check-report)
