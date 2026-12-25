;; task-result-value
;; 取成功任务结果信封 (ok value) 中的值。
;;
;; 语法
;; ----
;; (task-result-value r)
;;
;; 参数
;; ----
;; r : pair
;; (ok value) 形式的任务结果对象。
;;
;; 返回值
;; ----
;; any
;; 信封中的 value。
;;
;; 错误处理
;; ----
;; r 不是成功结果时抛出 type-error。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(check (task-result-value '(ok 42)) => 42)
(check (task-result-value '(ok "hello")) => "hello")
(check-catch 'type-error (task-result-value '(error value-error ())))
(check-catch 'type-error (task-result-value #f))

(check-report)
