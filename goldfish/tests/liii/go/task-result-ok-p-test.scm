;; task-result-ok?
;; 判断任务结果信封是否为成功结果 (ok value)。
;;
;; 语法
;; ----
;; (task-result-ok? r)
;;
;; 参数
;; ----
;; r : any
;; 待判断的任务结果对象。
;;
;; 返回值
;; ----
;; boolean
;; r 为 (ok value) 形式时返回 #t，否则返回 #f。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(check (task-result-ok? '(ok 1)) => #t)
(check (task-result-ok? '(ok)) => #f)
(check (task-result-ok? '(error value-error ())) => #f)
(check (task-result-ok? #f) => #f)
(check (task-result-ok? 'ok) => #f)
(check (task-result-ok? '()) => #f)

(check-report)
