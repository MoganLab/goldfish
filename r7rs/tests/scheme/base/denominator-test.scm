;; denominator
;; 返回有理数的分母部分。
;;
;;
;; 语法
;; ----
;; (denominator q)
;;
;; 参数
;; ----
;; q : rational?
;; 有理数。
;;
;; 返回值
;; ----
;; integer?
;; 返回有理数的分母部分。
;; 对于整数，分母是1；对于有理数a/b，返回b，b总是正整数。
;;
;; 说明
;; ----
;; 遵循 R7RS 6.2.6：当 q 为非精确（inexact）实数时，denominator 先将其精确化
;; （exact q）为最简分数再取分母，最后以 inexact 还原，结果保持非精确且恒为正。
;; 因此 (denominator 5.5) => 2.0、(denominator 5.0) => 1.0、
;; (denominator -5.5) => 2.0、(denominator (inexact (/ 6 4))) => 2.0。
;;
;; 错误处理
;; ----
;; type-error
;; 当参数不是有理数时抛出错误。

(import (liii check))
(import (scheme base))
(import (scheme inexact))

(check-set-mode! 'report-failed)

;; denominator测试
(check (denominator 1/2) => 2)
(check (denominator 4/5) => 5)
(check (denominator -3/7) => 7)
(check (denominator 5) => 1)
(check (denominator 0) => 1)
(check (denominator (inexact->exact 2.5)) => 2)
;; 补充denominator测试
(check (denominator 42) => 1)
(check (denominator -42) => 1)
(check (denominator 1/3) => 3)
(check (denominator 2) => 1)
(check (denominator -1/2) => 2)
(check (denominator (inexact->exact 5.5)) => 2)
(check (denominator (inexact->exact 0.25)) => 4)

(check (denominator 5.5) => 2.0)
(check (denominator 5.0) => 1.0)
(check (denominator -5.5) => 2.0)
(check (denominator 0.0) => 1.0)
(check (denominator (inexact (/ 6 4))) => 2.0)
(check (denominator (inexact 5)) => 1.0)
(check (denominator (inexact -5)) => 1.0)
(check (denominator 0.5) => 2.0)
(check (denominator -0.5) => 2.0)

(check-catch 'type-error (denominator +inf.0))
(check-catch 'type-error (denominator +nan.0))
(check-catch 'type-error (denominator 'a))
(check-catch 'type-error (denominator "x"))
(check-catch 'type-error (denominator 2.0+4.0i))

(check-report)
