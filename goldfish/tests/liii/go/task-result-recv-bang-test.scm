;; task-result-recv!
;; 从任务结果 channel 接收并拆包：成功返回结果值，失败重抛原异常。
;;
;; 语法
;; ----
;; (task-result-recv! ch)
;; (task-result-recv! ch timeout-ms)
;;
;; 参数
;; ----
;; ch : channel
;; spawn-task / spawn-task/source 产生的结果 channel。
;;
;; timeout-ms : integer
;; 可选，超时毫秒数；超时抛出 timeout-error。
;;
;; 返回值
;; ----
;; any
;; 成功结果 (ok value) 中的 value。
;;
;; 错误处理
;; ----
;; 收到 (error tag args) 时按 tag 与 args 重抛异常；
;; 超时抛出 timeout-error；结果对象非法时抛出 type-error。

(import (liii check) (liii go) (only (liii string) string-contains?))

(check-set-mode! 'report-failed)

;; 1. 成功路径

(define ch1 (make-chan 1))
(spawn-task (lambda (x) (+ x 1)) '(1) ch1)
(check (task-result-recv! ch1 2000) => 2)

;; 2. 失败重抛

(define ch2 (make-chan 1))
(spawn-task (lambda () (error 'value-error "boom")) '() ch2)
(check-catch 'value-error (task-result-recv! ch2 2000))

;; 3. 超时

(define ch3 (make-chan 1))
(check-catch 'timeout-error (task-result-recv! ch3 50))

;; 4. 手工投递结果信封也可被拆包（覆盖跨任务通道复用场景）

(define ch4 (make-chan 1))
(chan-send! ch4 '(ok 7))
(check (task-result-recv! ch4) => 7)

;; 5. 结果对象非法（非 (ok ...) / (error ...) 信封）时抛 type-error

(define ch5 (make-chan 1))
(chan-send! ch5 '(bogus))
(check-catch 'type-error (task-result-recv! ch5))

;; 6. 通道被关闭且无结果交付（返回 eof-object）时抛 value-error 明确指出未收到结果

(define ch6 (make-chan 1))
(chan-close! ch6)
(check-catch 'value-error (task-result-recv! ch6))

;; 7. 重抛时过程名里的 ~ 不应成为格式指令；用完整参数模拟未捕获错误的输出。
(let ((ch (make-chan 1)) (foo~ (lambda (x) x)))
  (spawn-task (lambda () (foo~ 1)) '() ch)
  (catch #t
    (lambda () (task-result-recv! ch 5000) (check #f => #t))
    (lambda (tag args)
      (check tag => 'unbound-variable)
      (check (cadr args) => 'foo~)
      (check (caddr args) => 'procedure)
      (check (string-contains? (apply format #f args) "unbound variable foo~ on worker")
        =>
        #t
      ) ;check
    ) ;lambda
  ) ;catch
) ;let

(check-report)
