;; -
;; 计算所有给定数字的差。
;;
;;
;; 语法
;; ----
;; (- num ...)
;;
;; 参数
;; ----
;; num : number?
;; 一个或多个数字。
;;
;; 返回值
;; ----
;; number?
;; 如果只有一个参数，返回其加法逆元（相反数）
;; 如果有多个参数，返回其所有参数左结合的差
;;
;; 错误处理
;; ----
;; type-error
;; 如果存在任何参数不是数字，抛出错误。
;; wrong-number-of-args
;; 如果没有提供参数，抛出错误。

(import (liii check))
(import (scheme base))

(display "STEP-minus-29: (check-set-mode! 'report-failed)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-set-mode! 'report-failed)

(display "STEP-minus-32: (check (- 5) => -5)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 5) => -5)
(display "STEP-minus-34: (check (- 2 1) => 1)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 2 1) => 1)
(display "STEP-minus-36: (check (- 7 2 1) => 4)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 7 2 1) => 4)
(display "STEP-minus-38: (check (- 10 1 2 3) => 4)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 10 1 2 3) => 4)
(display "STEP-minus-40: (check (- 1.5 0.5) => 1.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1.5 0.5) => 1.0)
(display "STEP-minus-42: (check" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check
  (< (abs (- 2.7 (- 6.98 2.5 1.78))) 1e-15)
  =>
  #t
) ;check
(display "STEP-minus-48: (check (- 2/3 1/3) => 1/3)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 2/3 1/3) => 1/3)
(display "STEP-minus-50: (check (- 1/2 1/5 1/7) => 11/70)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1/2 1/5 1/7) => 11/70)
(display "STEP-minus-52: (check (- 1 1/3) => 2/3)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1 1/3) => 2/3)
(display "STEP-minus-54: (check (- 2.0+2.0i 1.0+1.0i) => 1.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 2.0+2.0i 1.0+1.0i) => 1.0+1.0i)
(display "STEP-minus-56: (check (- 2.0+1.0i 1) => 1.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 2.0+1.0i 1) => 1.0+1.0i)
(display "STEP-minus-58: (check (- 1.0+1.0i 1/2) => 0.5+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1.0+1.0i 1/2) => 0.5+1.0i)
(display "STEP-minus-60: (check (- 3.0+4.0i 0.0+2.0i 1.0+1.0i) => 2.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 3.0+4.0i 0.0+2.0i 1.0+1.0i) => 2.0+1.0i)
(display "STEP-minus-62: (check (- -inf.0 1) => -inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- -inf.0 1) => -inf.0)
(display "STEP-minus-64: (check (- +inf.0 1) => +inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- +inf.0 1) => +inf.0)
(display "STEP-minus-66: (check (- +inf.0 1.0+1.0i) => +inf.0-1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- +inf.0 1.0+1.0i) => +inf.0-1.0i)
(display "STEP-minus-68: (check (- 1 +inf.0) => -inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1 +inf.0) => -inf.0)
(display "STEP-minus-70: (check (- 1 -inf.0) => +inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1 -inf.0) => +inf.0)
(display "STEP-minus-72: (check (- 1.0+1.0i +inf.0) => -inf.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (- 1.0+1.0i +inf.0) => -inf.0+1.0i)
(display "STEP-minus-74: (check-nan (- +nan.0 0.5) => +nan.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-nan (- +nan.0 0.5) => +nan.0)
(display "STEP-minus-76: (check-nan (- 1 2 +nan.0) => +nan.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-nan (- 1 2 +nan.0) => +nan.0)
(display "STEP-minus-78: (check-nan (- +inf.0 +inf.0) => +nan.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-nan (- +inf.0 +inf.0) => +nan.0)
(display "STEP-minus-80: (check-catch 'wrong-number-of-args (-))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'wrong-number-of-args (-))
(display "STEP-minus-82: (check-catch 'type-error (- 'hello 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (- 'hello 7))
(display "STEP-minus-84: (check-catch 'type-error (- \"world\" 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (- "world" 7))
(display "STEP-minus-86: (check-catch 'type-error (- #f 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (- #f 7))
(display "STEP-minus-88: (check-catch 'type-error (- '(1 3 5) 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (- '(1 3 5) 7))
(display "STEP-minus-90: (check-catch 'unbound-variable (- 1.0+1.0i 2i))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'unbound-variable (- 1.0+1.0i 2i))

(display "STEP-minus-93: (check-report)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-report)
