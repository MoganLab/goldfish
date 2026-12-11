;; rationalize
;; 将给定的实数简化为一个具有较小分母的近似有理数。
;;
;; 说明
;; ----
;; 遵循 R7RS 6.2.6 的精确性规则：当所有参与运算的参数都是精确数时，结果保持精确；
;; 当任一参数为非精确（inexact）实数时，结果为非精确。因此
;;   (rationalize (exact .3) 1/10) => 1/3（精确）
;;   (rationalize .3 1/10)         => 0.3333333333333333（非精确）
;; 单参形式 (rationalize x) 使用隐式容差，x 精确则结果精确，x 非精确则结果非精确。
;;
;;
;; 语法
;; ----
;; (rationalize x [within])
;;
;; 参数
;; ----
;; x : real?
;; 要简化的实数
;;
;; within : real?(可选)
;; 容差范围，表示结果与原始值之间的最大允许误差，输入0或仅有一个参数时within默认为0.000000000001。
;;
;; 返回值
;; ----
;; real?
;; 返回满足|(result - x)| <= within且分母最小的有理数；精确性由参数精确性决定（见“说明”）。
;;
;; 错误处理
;; ----
;; type-error
;; 当参数不是实数时抛出错误。
;; wrong-number-of-args
;; 当参数数量不为2个时抛出错误。

(import (liii check))
(import (scheme base))
(import (scheme inexact))

(check-set-mode! 'report-failed)

;; R7RS 6.2.6 官方示例：精确参数 → 精确结果
(check (rationalize (exact 0.3) 1/10) => 1/3)
(check (exact? (rationalize (exact 0.3) 1/10)) => #t)
;; R7RS 6.2.6 官方示例：非精确参数 → 非精确结果
(check (rationalize 0.3 1/10) => 0.3333333333333333)
(check (inexact? (rationalize 0.3 1/10)) => #t)

;; 两参形式：x 非精确、within 精确 → 非精确结果
(check (rationalize 0.5 0.1) => 0.5)
(check (inexact? (rationalize 0.5 0.1)) => #t)
(check (rationalize 0.33 0.01) => 0.3333333333333333)
(check (rationalize 0.333 0.02) => 0.3333333333333333)
(check (rationalize 3.14159265359 0.01) => 3.142857142857143)
(check (rationalize 3.14159265359 0.001) => 3.140625)
(check (rationalize 0.0 0.1) => 0.0)
(check (rationalize 1.0 0.0) => 1.0)
(check (rationalize 0.999 0.001) => 1.0)
(check (rationalize -0.5 0.1) => -0.5)
(check (rationalize 2.71828 0.0001) => 2.7183098591549295)
(check (rationalize 1.4142 0.001) => 1.4137931034482758)

;; 两参形式：x 精确、within 非精确 → 非精确结果
(check (rationalize 1/3 0.1) => 0.3333333333333333)
(check (inexact? (rationalize 1/3 0.1)) => #t)
;; 两参形式：x 非精确、within 非精确 → 非精确结果
(check (rationalize 0.3 0.1) => 0.3333333333333333)

;; 两参形式：x 精确、within 精确 → 精确结果
(check (rationalize 1/3 1/10) => 1/3)
(check (exact? (rationalize 1/3 1/10)) => #t)
(check (rationalize 2/3 0.05) => 0.6666666666666666)
(check (inexact? (rationalize 2/3 0.05)) => #t)

;; 单参形式：x 精确 → 精确结果；x 非精确 → 非精确结果
(check (rationalize 3) => 3)
(check (exact? (rationalize 3)) => #t)
(check (rationalize 3.14) => 3.14)
(check (inexact? (rationalize 3.14)) => #t)

(check-catch 'type-error (rationalize "hello" 0.1))
(check-catch 'wrong-number-of-args (rationalize 3.14 0.01 0.02))

(check-report)
