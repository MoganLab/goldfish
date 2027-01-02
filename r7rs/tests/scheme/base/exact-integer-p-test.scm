;; exact-integer?
;; 判断一个数值是否为精确整数。
;;
;;
;; 语法
;; ----
;; (exact-integer? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意类型的对象。
;;
;; 返回值
;; ----
;; boolean?
;; 如果 obj 是精确数值且为整数返回 #t，否则返回 #f。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 精确整数
(check-true (exact-integer? 42))
(check-true (exact-integer? -42))
(check-true (exact-integer? 0))
(check-true (exact-integer? 8/4))
;; 非精确整数是整数，但不是精确整数
(check-false (exact-integer? 42.0))
(check-false (exact-integer? 3.0))
(check-false (exact-integer? -2.0))
(check-false (exact-integer? 0.0))
;; 非整数
(check-false (exact-integer? 1/2))
(check-false (exact-integer? 3.14))
(check-false (exact-integer? 123.456))
;; 复数、无穷大、NaN
(check-false (exact-integer? 1.0+2.0i))
(check-false (exact-integer? +inf.0))
(check-false (exact-integer? +nan.0))
;; 非数值类型
(check-false (exact-integer? "42"))
(check-false (exact-integer? #t))
(check-false (exact-integer? 'symbol))
(check-false (exact-integer? '()))
(check-false (exact-integer? '(1 2)))
(check-false (exact-integer? (vector 1)))
(check-false (exact-integer? #\1))
(check-false (exact-integer? '1.0+0i))

(check-report)
