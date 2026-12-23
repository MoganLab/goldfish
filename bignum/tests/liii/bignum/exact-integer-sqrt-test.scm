;; exact-integer-sqrt
;; 计算非负整数的精确整数平方根及余数（支持大整数）。
;;
;; 语法
;; ----
;; (exact-integer-sqrt k)
;;
;; 参数
;; ----
;; k : exact-integer? 非负精确整数。
;;
;; 返回值
;; ----
;; values 两个值 s 和 r，满足 k = s^2 + r 且 k < (s+1)^2。

(import (liii check) (liii bignum))

(check-set-mode! 'report-failed)

(define (sqrt-list n)
  (call-with-values (lambda () (exact-integer-sqrt n)) list)
) ;define

(check (sqrt-list 0) => (list 0 0))
(check (sqrt-list 1) => (list 1 0))
(check (sqrt-list 4) => (list 2 0))
(check (sqrt-list 5) => (list 2 1))
(check (sqrt-list 8) => (list 2 4))
(check (sqrt-list 32) => (list 5 7))
(check (sqrt-list 1000) => (list 31 39))
(check (sqrt-list 1000000) => (list 1000 0))
(check (sqrt-list (- (expt 2 60) 1)) => (list 1073741823 2147483646))
(check (sqrt-list (expt 2 60)) => (list 1073741824 0))
(check (sqrt-list (expt 2 61)) => (list 1518500249 3000631951))
(check (sqrt-list (expt 2 119)) => (list 815238614083298888 443242361398135744))
(check (sqrt-list (expt 2 120)) => (list 1152921504606846976 0))
(check (sqrt-list (expt 2 121)) => (list 1630477228166597776 1772969445592542976))
(check (sqrt-list (expt 10 39)) => (list 31622776601683793319 62545769258890964239))
(check (sqrt-list (expt 2 140)) => (list (expt 2 70) 0))
(check
  (sqrt-list (+ (expt 10 20) 5))
  => (list (expt 10 10) 5)
) ;check

(check-report)
