;; (liii go) 捕获自由变量遮蔽 worker 调度与信封投递关键字回归测试
;;
;; 当用户过程捕获的自由变量名与 worker 侧信封包装、错误富化或通信原语同名时
;; （例如 list、chan-send!、catch、assq、defined?、rootlet、format 等），
;; worker 侧向结果通道投递信封的逻辑不得被遮蔽，主会话不应永久阻塞，且必须
;; 正确收到任务结果或异常信封。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;; (spawn-task/source src env args ch)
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
;; 接收超时时间（毫秒）。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme base)
  (liii go)
  (liii check)
  (only (liii string) string-contains?)
) ;import

(check-set-mode! 'report-failed)

;; 1. 捕获同名符号 list：正常返回不被遮蔽
(let ((list 100) (ch (make-chan 1)))
  (spawn-task (lambda () list) '() ch)
  (check (task-result-recv! ch 3000) => 100)
) ;let

;; 2. 捕获同名符号 chan-send!：正常返回不被遮蔽
(let ((chan-send! "sentinel") (ch (make-chan 1)))
  (spawn-task (lambda () chan-send!) '() ch)
  (check (task-result-recv! ch 3000) => "sentinel")
) ;let

;; 3. 捕获同名符号 catch：正常返回不被遮蔽
(let ((catch 'trapped) (ch (make-chan 1)))
  (spawn-task (lambda () catch) '() ch)
  (check (task-result-recv! ch 3000) => 'trapped)
) ;let

;; 4. 捕获同名符号时用户代码抛出异常：异常信封仍能投递回主会话
(let ((chan-send! #f) (list #f) (ch (make-chan 1)))
  (spawn-task (lambda () (error 'my-error "boom" chan-send! list)) '() ch)
  (let ((r (chan-recv! ch 3000 #f)))
    (check (task-result-error? r) => #t)
    (check (task-result-error-tag r) => 'my-error)
  ) ;let
) ;let

;; 5. 捕获同名符号时触发 unbound-variable 富化：富化代码不被遮蔽
(let ((rootlet #f) (assq #f) (defined? #f) (format #f) (ch (make-chan 1)))
  (let ((untransportable-proc (lambda () (display rootlet))))
    (spawn-task (lambda ()
                  ;; 先确认用户过程看到的是捕获的 #f，而非 worker 的同名原语。
                  (when (or rootlet assq defined? format)
                    (error 'capture-error "expected shadowed bindings")
                  ) ;when
                  (untransportable-proc)
                ) ;lambda
      '()
      ch
    ) ;spawn-task
    (let ((r (chan-recv! ch 3000 #f)))
      (check (task-result-error? r) => #t)
      (check (task-result-error-tag r) => 'unbound-variable)
      (check (string-contains? (car (task-result-error-args r)) "not serializable")
        =>
        #t
      ) ;check
    ) ;let
  ) ;let
) ;let

;; 6. 多符号组合遮蔽且通过 spawn-task/source 提交：正常返回
(let ((env (let ((list 1) (chan-send! 2) (catch 3) (format 4)) (curlet)))
      (src '(lambda () (+ list chan-send! catch format)))
      (ch (make-chan 1))
     ) ;
  (spawn-task/source src env '() ch)
  (check (task-result-recv! ch 3000) => 10)
) ;let

(check-report)
