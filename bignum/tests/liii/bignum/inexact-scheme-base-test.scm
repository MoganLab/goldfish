;; inexact
;; 回归：+bignum 模式下，脚本显式 (import (scheme base)) 后，
;; inexact 仍应将 bigint 转为非精确数，而非被原生实现遮蔽后对 bigint
;; 报 type-error。
;;
;; 语法
;; ----
;; (inexact z)
;;
;; 参数
;; ----
;; z : number? 数值。
;;
;; 返回值
;; ----
;; number? 对应的非精确数值。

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

(assert 0.0 (inexact 0))
(assert -1.0 (inexact -1))
(assert 1.5 (inexact (/ 6 4)))
(assert #t (inexact? (inexact (expt 2 1000))))

(display "PASS: ") (display passed)
(display " FAIL: ") (display failed) (newline)
(when (positive? failed) (exit -1))
