;; check-nan
;; 断言表达式求值结果与期望值相等，并把「两边都是 NaN」视为相等。
;;
;; 语法
;; ----
;; (check-nan expr => expected)
;;
;; 参数
;; ----
;; expr : any
;; 要求值并验证的表达式。
;; expected : any
;; 期望结果值。
;;
;; 返回值
;; ----
;; unspecified
;; 断言结果会被纳入 check-report 统计。
;;
;; 说明
;; ----
;; 比较规则：
;; 1. 两边都是 NaN（nan? 均为 #t）视为相等；
;; 2. 只有一边是 NaN 视为不等；
;; 3. 其余情况回退 equal?。
;; R7RS 6.1 未指定 NaN 的 eqv? / equal? 行为，goldfish 按 IEEE 754 判定 NaN 不等于
;; 自身，因此断言 NaN 值本身必须用 check-nan，或改用谓词断言
;; (check (nan? expr) => #t)。
;; 复数只要实部或虚部含 NaN，nan? 即返回 #t，这类数值同样按「两边都是 NaN」处理。

(import (liii check) (liii subprocess) (liii either) (liii sys))

(check-set-mode! 'report-failed)

;; 两边都是 NaN 视为相等
(check-nan +nan.0 => +nan.0)
(check-nan (- +inf.0 +inf.0) => +nan.0)
(check-nan (+ +inf.0 -inf.0) => +nan.0)
(check-nan (* 0.0 +nan.0) => +nan.0)
(check-nan (/ +nan.0 1.0) => +nan.0)
;; 复数：实部或虚部含 NaN 即视为 NaN
(check-nan 5.0+nan.0i => +nan.0+5.0i)

;; 非 NaN 回退 equal?
(check-nan (+ 1 2) => 3)
(check-nan 1.0 => 1.0)
(check-nan '(a b) => '(a b))
(check-nan "goldfish" => "goldfish")

;; 只有一边是 NaN 时必须失败：用子进程验证，避免污染当前统计
(let ((res (run-either (list (executable)
                         "-e"
                         "(import (liii check))\n(check-nan +nan.0 => 1.0)\n(check-report)"
                       ) ;list
             :stdout 'capture
             :stderr 'capture
           ) ;run-either
      ) ;res
     ) ;
  (check-true (either-left? res))
  (check-true
    (not (zero? (process-error-code (to-left res))))
  ) ;check-true
) ;let

(check-report)
