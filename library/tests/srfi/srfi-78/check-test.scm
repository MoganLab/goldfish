;; check
;; 对表达式求值结果进行断言。
;;
;; 语法
;; ----
;; (check expr => expected)
;; (check expr (=> equal) expected)
;;
;; 参数
;; ----
;; expr : any
;; 待求值与验证的表达式。
;; expected : any
;; 期望的求值结果。
;; equal : procedure? (可选，默认 equal?)
;; 结果比较判定过程。
;;
;; 返回值
;; ----
;; unspecified
;; 断言结果会被计入当前模式下的统计信息中。
;;
;; 说明
;; ----
;; 默认比较器仍是 equal?，语义不变：NaN 不等于任何值，包括自身。
;; 仅当默认 equal? 判不等、且两边都是 NaN 时额外输出提示，指向 (liii check)
;; 的 check-nan，避免 actual 与 expected 打印出来一模一样却失败；
;; 显式传入 (=> equal) 时不追加提示。

(import (srfi srfi-78) (liii string))

(check-set-mode! 'report-failed)

(check (+ 1 2) => 3)
(check '(a b c) => '(a b c))
(check (list 1 2 3) => '(1 2 3))

;; 自定义比较器
(check 42 (=> =) 42)
(check '(1 2) (=> equal?) '(1 2))

;; 捕获一条预期失败的断言输出，随后重置统计，避免污染本文件的 check-report

(define (capture-check-output thunk)
  (let ((output (with-output-to-string thunk)))
    (check-reset!)
    output
  ) ;let
) ;define

;; 两边都是 NaN：equal? 判不等而失败，并提示改用 check-nan
(let ((output (capture-check-output (lambda () (check +nan.0 => +nan.0)))))
  (check (string-contains? output "*** failed ***") => #t)
  (check (string-contains? output "check-nan") => #t)
) ;let

;; 只有一边是 NaN：失败但不输出提示
(let ((output (capture-check-output (lambda () (check +nan.0 => 1.0)))))
  (check (string-contains? output "*** failed ***") => #t)
  (check (string-contains? output "check-nan") => #f)
) ;let

;; 自定义比较器：失败但不输出提示
(let ((output (capture-check-output (lambda () (check +nan.0 (=> eqv?) +nan.0)))))
  (check (string-contains? output "*** failed ***") => #t)
  (check (string-contains? output "check-nan") => #f)
) ;let

(check-report)
