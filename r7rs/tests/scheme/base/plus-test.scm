;; +
;; 计算所有给定数字的和。
;;
;;
;; 语法
;; ----
;; (+ num ...)
;;
;; 参数
;; ----
;; num : number?
;; 任意个数字。
;;
;; 返回值
;; ----
;; number?
;; 如果没有参数，返回加法单位元 0
;; 否则，返回其所有参数的和
;;
;; 错误处理
;; ----
;; type-error
;; 如果存在任何参数不是数字，抛出错误。

(import (liii check))
(import (scheme base))

(display "STEP-plus-27: (check-set-mode! 'report-failed)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-set-mode! 'report-failed)

(display "STEP-plus-30: (check (+) => 0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+) => 0)
(display "STEP-plus-32: (check (+ 1) => 1)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1) => 1)
(display "STEP-plus-34: (check (+ 1 2) => 3)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1 2) => 3)
(display "STEP-plus-36: (check (+ 1 2 3) => 6)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1 2 3) => 6)
(display "STEP-plus-38: (check (+ 1 2 3 4) => 10)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1 2 3 4) => 10)
(display "STEP-plus-40: (check (+ 1.5 2.5) => 4.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1.5 2.5) => 4.0)
(display "STEP-plus-42: (check (+ 0.1 0.2) => 0.30000000000000004)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 0.1 0.2) => 0.30000000000000004)
(display "STEP-plus-44: (check" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check
  (< (abs (- 3.3 (+ 1.1 2.2))) 1e-15)
  =>
  #t
) ;check
(display "STEP-plus-50: (check (+ 1/2 1/2) => 1)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1/2 1/2) => 1)
(display "STEP-plus-52: (check (+ 1/3 1/2) => 5/6)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1/3 1/2) => 5/6)
(display "STEP-plus-54: (check (+ 1/3 1/4 1/5) => 47/60)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1/3 1/4 1/5) => 47/60)
(display "STEP-plus-56: (check (+ 1.0+1.0i 2.0+2.0i) => 3.0+3.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1.0+1.0i 2.0+2.0i) => 3.0+3.0i)
(display "STEP-plus-58: (check (+ 3.0+2.0i 4.0-3.0i) => 7.0-1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 3.0+2.0i 4.0-3.0i) => 7.0-1.0i)
(display "STEP-plus-60: (check (+ 1.0+1.0i 1) => 2.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1.0+1.0i 1) => 2.0+1.0i)
(display "STEP-plus-62: (check (+ 1.0+1.0i 1/2) => 1.5+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1.0+1.0i 1/2) => 1.5+1.0i)
(display "STEP-plus-64: (check (+ +inf.0 0.7) => +inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ +inf.0 0.7) => +inf.0)
(display "STEP-plus-66: (check (+ -inf.0 7) => -inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ -inf.0 7) => -inf.0)
(display "STEP-plus-68: (check (+ +inf.0 1.0+1.0i) => +inf.0+1.0i)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ +inf.0 1.0+1.0i) => +inf.0+1.0i)
(display "STEP-plus-70: (check-nan (+ +nan.0 1) => +nan.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-nan (+ +nan.0 1) => +nan.0)
(display "STEP-plus-72: (check-nan (+ +inf.0 -inf.0) => +nan.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-nan (+ +inf.0 -inf.0) => +nan.0)
(display "STEP-plus-74: (check (+ 1e+308 1e+308) => +inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 1e+308 1e+308) => +inf.0)
(display "STEP-plus-76: (check (+ -1e+308 -1e+308) => -inf.0)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ -1e+308 -1e+308) => -inf.0)
(display "STEP-plus-78: (check (+ 9223372036854775807 1) => -9223372036854775808)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check (+ 9223372036854775807 1) => -9223372036854775808)
(display "STEP-plus-80: (check-catch 'type-error (+ 'hello 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (+ 'hello 7))
(display "STEP-plus-82: (check-catch 'type-error (+ \"world\" 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (+ "world" 7))
(display "STEP-plus-84: (check-catch 'type-error (+ #t 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (+ #t 7))
(display "STEP-plus-86: (check-catch 'type-error (+ '(1 3 5) 7))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'type-error (+ '(1 3 5) 7))
(display "STEP-plus-88: (check-catch 'unbound-variable (+ 1.0+1.0i 2i))" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-catch 'unbound-variable (+ 1.0+1.0i 2i))

(display "STEP-plus-91: (check-report)" (current-error-port)) (newline (current-error-port)) (flush-output-port (current-error-port))
(check-report)
