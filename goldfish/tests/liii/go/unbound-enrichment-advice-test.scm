;; (liii go) unbound-variable 富化建议一致性回归测试
;;
;; 富化诊断此前建议 "pass it as an argument"，但实参预检会拒绝 procedure/macro/
;; syntax 形参，按此建议操作会触发另一个 type-error 而非解决 worker 失败。
;; 本测试验证富化消息不再建议把被拒绝的值本身作为实参传递，且预检对直接传递
;; procedure 仍正确报 type-error。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;; (task-result-recv! ch timeout-ms)
;;
;; 参数
;; ----
;; f : procedure
;; 在 worker 中执行的过程。
;; args : list
;; 传给 f 的参数列表。
;; ch : channel
;; 结果 channel。
;; timeout-ms : integer
;; 接收结果的超时毫秒数。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme base) (liii go) (liii check) (liii string))

(check-set-mode! 'report-failed)

(define (helper x)
  (+ x 1)
) ;define

;; 1. 富化消息不再包含误导性的 "pass it as an argument" 建议。
(let ((ch (make-chan 1)))
  (spawn-task (lambda () (helper 1)) '() ch)
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "not serializable") => #t)
    ;; 不再建议把被拒绝的值本身作为实参传递
    (check (string-contains? (car args) "pass it as an argument") => #f)
    (check (string-contains? (car args) "inline it in the task body") => #t)
    (check (string-contains? (car args) "import its library") => #t)
  ) ;let*
) ;let

;; 2. 直接把 procedure 作为实参传递仍被预检拒绝（按旧建议操作会再触发 type-error）。
(let ((ch (make-chan 1)))
  (check-catch 'type-error (spawn-task (lambda (h) (h 1)) (list helper) ch))
) ;let

(check-report)
