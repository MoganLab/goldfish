;; integer?
;; 判断一个对象是否是整数（包括整数）。
;;
;;
;; 语法
;; ----
;; (integer? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意类型的对象。
;;
;; 返回值
;; ----
;; boolean?
;; 如果 obj 是数值类型（整数）返回 #t，否则返回 #f。
;;
;; 错误处理
;; ----
;; 无错误情况。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 精确整数
(check-true (integer? 123))
(check-true (integer? -2))
(check-true (integer? 0))
(check-true (integer? 8/4))
;; 非精确整数（R7RS 6.2.6：整数包含非精确整数）
(check-true (integer? 3.0))
(check-true (integer? -2.0))
(check-true (integer? 0.0))
;; 非整数
(check-false (integer? 123.456))
(check-false (integer? 3.5))
(check-false (integer? 1/2))
(check-false (integer? 1/3))
;; 无穷大与 NaN 不是实数，更不是整数
(check-false (integer? +inf.0))
(check-false (integer? -inf.0))
(check-false (integer? +nan.0))
;; 复数（非实数）不是整数
(check-false (integer? 1.0+2.0i))
;; 非数值类型
(check-false (integer? "123"))
(check-false (integer? #t))
(check-false (integer? 'symbol))
(check-false (integer? '(1 2 3)))

(check-report)
