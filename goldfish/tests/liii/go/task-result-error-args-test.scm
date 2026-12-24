;; task-result-error-args
;; 取失败任务结果信封 (error tag args) 中的错误参数列表。
;;
;; 语法
;; ----
;; (task-result-error-args r)
;;
;; 参数
;; ----
;; r : pair
;; (error tag args) 形式的任务结果对象。
;;
;; 返回值
;; ----
;; list
;; 信封中的错误参数列表。
;;
;; 错误处理
;; ----
;; r 不是失败结果时抛出 type-error。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(check (task-result-error-args '(error value-error ("boom" 1))) => '("boom" 1))
(check-catch 'type-error (task-result-error-args '(ok 1)))
(check-catch 'type-error (task-result-error-args #f))

(check-report)
