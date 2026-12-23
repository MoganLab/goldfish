;; exact-integer-sqrt
;; 回归：+bignum 模式下，脚本显式 (import (scheme base)) 后，
;; exact-integer-sqrt 仍应正确计算大整数平方根与余数，而非被原生实现
;; 遮蔽后报 type-error 或因浮点 sqrt 舍入返回非法余数。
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

;; 本文件刻意只导入 (scheme base) 与 (scheme write)，模拟只使用标准 R7RS 库
;; 的真实用户脚本，验证 bignum 适配在 (scheme base) 重复导入后仍生效。

(import (scheme base) (scheme write))

(define passed 0)
(define failed 0)

(define (sqrt-list n)
  (call-with-values (lambda () (exact-integer-sqrt n)) list)
) ;define

(define (assert expected actual)
  (if (equal? expected actual)
    (set! passed (+ passed 1))
    (begin
      (set! failed (+ failed 1))
      (display "FAIL: expected ")
      (write expected)
      (display " actual ")
      (write actual)
      (newline)
    ) ;begin
  ) ;if
) ;define

;; 小整数
(assert (list 0 0) (sqrt-list 0))
(assert (list 1 0) (sqrt-list 1))
(assert (list 2 1) (sqrt-list 5))
(assert (list 5 7) (sqrt-list 32))
;; 原生整数边界（原生 sqrt 浮点舍入会出错）
(assert (list 1073741823 2147483646) (sqrt-list (- (expt 2 60) 1)))
(assert (list 1073741824 0) (sqrt-list (expt 2 60)))
;; bigint
(assert (list 815238614083298888 443242361398135744) (sqrt-list (expt 2 119)))
(assert (list 1152921504606846976 0) (sqrt-list (expt 2 120)))
(assert (list (expt 2 70) 0) (sqrt-list (expt 2 140)))

(display "PASS: ") (display passed)
(display " FAIL: ") (display failed) (newline)
(when (positive? failed) (exit -1))
