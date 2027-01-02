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
(check-false (integer? '()))
(check-false (integer? "3"))
(check-false (integer? #\3))
(check-false (integer? (vector 3)))
;; 虚部为非精确 0.0 的复数保留为复数（非 real?），故不是 integer?
(check-false (integer? 1.0+0.0i))
(check-false (integer? 3.0+0.0i))
;; 虚部为精确零（0）的复数在 reader 归一化为实数（如 3+0i 即整数 3）
(check-true (integer? 3+0i))
;; TODO: 3.0+0i 按 R7RS 6.2.5 虚部为精确零故为实数（inexact），integer? 应为 #t、
;; exact-integer? 应为 #f；当前 s7 reader 将其直接归一化为浮点数 3.0（未保留
;; T_COMPLEX 表示），结果数值碰巧一致，后续可核对是否需保留复数表示。
(check-true (integer? 3.0+0i))
(check-false (exact-integer? 3.0+0i))
(check-false (exact? 3.0+0i))
;; 负数零与极大非精确整数
(check-true (integer? -0.0))
(check-true (integer? 1e20))
(check-true (integer? -1e20))
(check-true (integer? 9007199254740992.0))
(check-false (integer? 4.5e-320))

(check-report)
