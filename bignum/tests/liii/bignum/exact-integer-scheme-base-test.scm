;; exact-integer?
;; 回归：+bignum 模式下，脚本显式 (import (scheme base)) 后，
;; exact-integer? 仍应识别 bigint 为精确整数，而非被原生实现遮蔽。
;;
;; 语法
;; ----
;; (exact-integer? obj)
;;
;; 参数
;; ----
;; obj : any? 任意对象。
;;
;; 返回值
;; ----
;; boolean? 若为精确整数返回 #t，否则 #f。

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

(assert #t (exact-integer? 0))
(assert #t (exact-integer? -1))
(assert #f (exact-integer? 1.0))
(assert #f (exact-integer? 1/2))
(assert #t (exact-integer? (expt 2 63)))
(assert #t (exact-integer? (expt 2 119)))
(assert #t (exact-integer? (- (expt 2 140))))
(assert #f (exact-integer? "123"))

(display "PASS: ") (display passed)
(display " FAIL: ") (display failed) (newline)
(when (positive? failed) (exit -1))
