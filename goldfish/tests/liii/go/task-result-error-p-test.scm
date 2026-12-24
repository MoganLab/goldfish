;; task-result-error?
;; 判断任务结果信封是否为失败结果 (error tag args)。
;;
;; 语法
;; ----
;; (task-result-error? r)
;;
;; 参数
;; ----
;; r : any
;; 待判断的任务结果对象。
;;
;; 返回值
;; ----
;; boolean
;; r 为 (error tag args) 形式时返回 #t，否则返回 #f。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(check (task-result-error? '(error value-error ("boom"))) => #t)
(check (task-result-error? '(ok 1)) => #f)
(check (task-result-error? #f) => #f)
(check (task-result-error? 'error) => #f)
(check (task-result-error? '()) => #f)

(check-report)
