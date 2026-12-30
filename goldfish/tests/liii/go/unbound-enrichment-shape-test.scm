;; (liii go) unbound-variable 富化形状识别回归测试
;;
;; worker 侧的 unbound-variable 富化此前会对任何第二参数匹配 dropped 符号的
;; unbound-variable 异常生效，包括应用代码显式抛出的 (error 'unbound-variable
;; "自定义消息" sym)，从而用序列化诊断覆盖应用原始消息。本测试验证富化仅对
;; s7 运行时生成的 unbound-variable 错误形状生效，显式抛出的同名异常保留原始消息。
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

;; helper 是主会话中的过程，引用时会因不可序列化被 dropped。
;; 注意：任务体中 (if #f helper) 使 helper 成为词法自由变量被捕获分析，
;; 但 (error ...) 显式抛出使用同名符号 'helper 作为错误参数。
(define (helper x) (+ x 1))

;; 1. 显式抛出的 unbound-variable 错误：富化不应覆盖自定义消息。
(let ((ch (make-chan 1)))
  (spawn-task
    (lambda () (if #f helper) (error 'unbound-variable "custom lookup failed" 'helper))
    '()
    ch)
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    ;; 原始自定义消息保留，未被序列化诊断覆盖
    (check (car args) => "custom lookup failed")
    (check (list-ref args 1) => 'helper)
    ;; 不应出现富化诊断关键词
    (check (string-contains? (car args) "not serializable") => #f)
  ) ;let*
) ;let

;; 2. 真正运行时生成的 unbound-variable（引用被 dropped 的过程）仍被富化。
(let ((ch (make-chan 1)))
  (spawn-task (lambda () (helper 1)) '() ch)
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "not serializable") => #t)
    (check (list-ref args 1) => 'helper)
    (check (list-ref args 2) => 'procedure)
  ) ;let*
) ;let

;; 3. 显式抛出的错误使用 dropped 符号作为第三参数也不应触发富化。
(let ((ch (make-chan 1)))
  (spawn-task
    (lambda () (if #f helper) (error 'unbound-variable "lookup" 'ctx 'helper))
    '()
    ch)
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (car args) => "lookup")
  ) ;let*
) ;let

;; 4. 自定义消息以 "unbound variable " 开头但不含 ~S 占位符时也不触发富化。
(let ((ch (make-chan 1)))
  (spawn-task
    (lambda ()
      (if #f helper)
      (error 'unbound-variable "unbound variable in lookup" 'helper)
    ) ;lambda
    '()
    ch
  ) ;spawn-task
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (car args) => "unbound variable in lookup")
    (check (list-ref args 1) => 'helper)
    (check (= (length args) 2) => #t)
  ) ;let*
) ;let

;; 5. 即使前缀包含 ~S，也必须完整匹配运行时格式串、参数数量和类型。
(for-each
  (lambda (args)
    (let ((ch (make-chan 1)))
      (spawn-task
        (lambda (payload) (if #f helper) (apply error 'unbound-variable payload))
        (list args)
        ch
      ) ;spawn-task
      (let ((r (chan-recv! ch 5000 #f)))
        (check (task-result-error-tag r) => 'unbound-variable)
        (check (task-result-error-args r) => args)
      ) ;let
    ) ;let
  ) ;lambda
  '(("unbound variable ~S in local dictionary" helper)
    ("unbound variable ~S" helper extra)
    ("unbound variable ~S in ~S" helper "dictionary")
    ("unbound variable ~S, perhaps ~S?" helper 42)
    ("~S is unbound in (set! ~S ~S)" helper other 1))
) ;for-each

;; 6. 真正的 set! 异常仍保留富化诊断和原始参数。
(let ((ch (make-chan 1)))
  (spawn-task (lambda () (set! helper 1)) '() ch)
  (let ((r (chan-recv! ch 5000 #f)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (cdr (task-result-error-args r))
      => '(helper procedure ("~S is unbound in (set! ~S ~S)" helper helper 1))
    ) ;check
  ) ;let
) ;let

(check-report)
