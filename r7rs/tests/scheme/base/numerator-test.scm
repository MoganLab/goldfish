;; numerator
;; 返回有理数的分子部分。
;;
;;
;; 语法
;; ----
;; (numerator q)
;;
;; 参数
;; ----
;; q : rational?
;; 有理数。
;;
;; 返回值
;; ----
;; integer?
;; 返回有理数的分子部分。
;; 对于整数，分子是整数本身；对于有理数a/b，返回a。
;;
;; 说明
;; ----
;; 遵循 R7RS 6.2.6：当 q 为非精确（inexact）实数时，numerator 先将其精确化
;; （exact q）为最简分数再取分子，最后以 inexact 还原，结果保持非精确。
;; 因此 (numerator 5.5) => 11.0、(numerator 5.0) => 5.0、(numerator -5.5) => -11.0。
;;
;; 错误处理
;; ----
;; type-error
;; 当参数不是有理数时抛出错误。

(import (liii check))
(import (scheme base))
(import (scheme inexact))

(check-set-mode! 'report-failed)

;; numerator测试
(check (numerator 1/2) => 1)
(check (numerator 4/5) => 4)
(check (numerator -3/7) => -3)
(check (numerator 5) => 5)
(check (numerator 0) => 0)
(check (numerator (inexact->exact 2.5)) => 5)
;; 补充numerator测试
(check (numerator 42) => 42)
(check (numerator -42) => -42)
(check (numerator 1/3) => 1)
(check (numerator 2) => 2)
(check (numerator -1/2) => -1)
(check (numerator 0) => 0)

(check (numerator 5.5) => 11.0)
(check (numerator 5.0) => 5.0)
(check (numerator -5.5) => -11.0)
(check (numerator 0.0) => 0.0)
(check (numerator (inexact (/ 6 4))) => 3.0)
(check (numerator (inexact 5)) => 5.0)
(check (numerator (inexact -5)) => -5.0)
(check (numerator 0.5) => 1.0)
(check (numerator -0.5) => -1.0)

(check-catch 'type-error (numerator +inf.0))
(check-catch 'type-error (numerator +nan.0))
(check-catch 'type-error (numerator 'a))
(check-catch 'type-error (numerator "x"))
(check-catch 'type-error (numerator 2.0+4.0i))

(check-report)
