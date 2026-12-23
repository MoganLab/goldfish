;; square
;; 回归：+bignum 模式下，脚本显式 (import (scheme base)) 后，
;; square 仍应正确计算大整数平方，而非被原生实现遮蔽后溢出或报错。
;;
;; 语法
;; ----
;; (square z)
;;
;; 参数
;; ----
;; z : number? 数值。
;;
;; 返回值
;; ----
;; number? 平方结果。

;; 本文件刻意只导入 (scheme base) 与 (scheme write)，模拟只使用标准 R7RS 库
;; 的真实用户脚本，验证 bignum 适配在 (scheme base) 重复导入后仍生效。

(import (scheme base) (scheme write))

(define passed 0)
(define failed 0)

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

(assert 0 (square 0))
(assert 9 (square -3))
(assert 1/4 (square 1/2))
(assert (expt 2 62) (square (expt 2 31)))
(assert (expt 2 64) (square (expt 2 32)))
(assert (expt 2 140) (square (expt 2 70)))
(assert (expt 2 140) (square (- (expt 2 70))))

(display "PASS: ") (display passed)
(display " FAIL: ") (display failed) (newline)
(when (positive? failed) (exit -1))
