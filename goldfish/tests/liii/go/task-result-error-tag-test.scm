;; task-result-error-tag
;; 取失败任务结果信封 (error tag args) 中的错误标签。
;;
;; 语法
;; ----
;; (task-result-error-tag r)
;;
;; 参数
;; ----
;; r : pair
;; (error tag args) 形式的任务结果对象。
;;
;; 返回值
;; ----
;; symbol
;; 信封中的错误标签。
;;
;; 错误处理
;; ----
;; r 不是失败结果时抛出 type-error。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(check (task-result-error-tag '(error value-error ("boom" 1))) => 'value-error)
(check-catch 'type-error (task-result-error-tag '(ok 1)))
(check-catch 'type-error (task-result-error-tag #f))

(check-report)
