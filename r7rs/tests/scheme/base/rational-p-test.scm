;; rational?
;; 判断一个对象是否是有理数。
;;
;; R7RS 6.2.6：有理数包含所有有限实数（精确整数、精确有理数、非精确有限实数），
;; 只有 +inf.0 / -inf.0 / +nan.0 不是有理数。
;;
;;
;; 语法
;; ----
;; (rational? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意类型的对象。
;;
;; 返回值
;; ----
;; boolean?
;; 如果 obj 是有理数返回 #t，否则返回 #f。
;;
;; 错误处理
;; ----
;; 无错误情况。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 精确整数与精确有理数都是有理数
(check-true (rational? 123))
(check-true (rational? 1/2))
(check-true (rational? 2))
;; 非精确有限实数都是有理数（R7RS 6.2.6：有理数包含所有有限实数）
(check-true (rational? 123.456))
(check-true (rational? 1.5))
(check-true (rational? 3.0))
(check-true (rational? -2.0))
(check-true (rational? 0.0))
(check-true (rational? 9007199254740991.0))
(check-true (rational? 9007199254740992.0))
(check-true (rational? 1.7976931348623157e+308))
;; 无穷大与 NaN 不是实数级别的有理数
(check-false (rational? +inf.0))
(check-false (rational? -inf.0))
(check-false (rational? +nan.0))
;; 复数（非实数）不是有理数
(check-false (rational? 1.0+2.0i))
;; 非数值类型
(check-false (rational? "123"))
(check-false (rational? #t))
(check-false (rational? 'symbol))
(check-false (rational? '(1 2 3)))

(check-report)
