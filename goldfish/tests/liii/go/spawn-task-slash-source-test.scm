;; spawn-task/source
;; 源码级任务提交：把过程源码表达式连同捕获环境一起投递到后台 worker，
;; 结果按任务结果协议送入指定 channel：(ok value) | (error tag args)。
;;
;; 语法
;; ----
;; (spawn-task/source src env args ch)
;;
;; 参数
;; ----
;; src : pair | symbol
;; 过程源码表达式（lambda 列表，或解析为过程的全局符号）。
;;
;; env : let
;; 自由变量的捕获环境（通常是定义点的 funclet 或其派生 inlet）。
;;
;; args : list
;; 传给过程的参数列表。
;;
;; ch : channel
;; 结果 channel，任务结束（含前导 import 失败）后收到恰好一个结果对象。
;;
;; 返回值
;; ----
;; unspecified

(import (liii check) (liii string) (liii go))

(check-set-mode! 'report-failed)

;; 1. 基本调用：lambda 源码

(define ch1 (make-chan 1))
(spawn-task/source (procedure-source (lambda (x) (+ x 1))) (rootlet) '(41) ch1)
(check (chan-recv! ch1 2000) => '(ok 42))

;; 2. 自由变量在 env 中解析

(define ch2 (make-chan 1))
(spawn-task/source (procedure-source (lambda (x) (* x factor)))
  (inlet (cons 'factor 10))
  '(5)
  ch2
) ;spawn-task/source
(check (chan-recv! ch2 2000) => '(ok 50))

;; 3. 参数类型校验

(define ch3 (make-chan 1))
(check-catch 'type-error (spawn-task/source 123 (rootlet) '() ch3))
(check-catch 'type-error (spawn-task/source '(lambda () 1) "not-env" '() ch3))
(check-catch 'type-error
  (spawn-task/source '(lambda () 1) (rootlet) "not-list" ch3)
) ;check-catch
(check-catch 'type-error
  (spawn-task/source '(lambda () 1) (rootlet) '() "not-chan")
) ;check-catch

;; 4. 异常回传

(define ch4 (make-chan 1))
(spawn-task/source '(lambda () (error 'value-error "boom")) (rootlet) '() ch4)
(let ((r (chan-recv! ch4 2000)))
  (check (task-result-error? r) => #t)
  (check (task-result-error-tag r) => 'value-error)
) ;let

;; 5. 实参预检：process 实参抛 type-error，消息带 spawn-task/source 与参数序号
(let ((ch (make-chan 1)))
  (let ((msg
          (catch #t
            (lambda ()
              (spawn-task/source '(lambda (f) (f 1)) (rootlet) (list (lambda (x) x)) ch)
              #f
            ) ;lambda
            (lambda (tag args) (if (eq? tag 'type-error) (car args) #f))
          ) ;catch
        ) ;msg
       ) ;
    (check (and (string? msg) (string-contains? msg "spawn-task/source")) => #t)
    (check (string-contains? msg "argument 1") => #t)
  ) ;let
) ;let

;; 6. 显式 env 中的不可序列化自由变量：丢弃并在 worker 报 unbound-variable 时富化
(let ((ch (make-chan 1)) (env (inlet 'custom-helper (lambda (x) x))))
  (spawn-task/source '(lambda (v) (custom-helper v)) env '(9) ch)
  (let* ((r (chan-recv! ch 2000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "custom-helper") => #t)
    (check (list-ref args 1) => 'custom-helper)
    (check (list-ref args 2) => 'procedure)
  ) ;let*
) ;let

;; 7. 非 unbound-variable 异常（如 value-error）的参数中即使带有 dropped 符号，
;; 也保留原始错误消息与参数结构，不被误改写为 unbound-variable 诊断。
(let ((ch (make-chan 1)) (env (inlet 'custom-helper (lambda (x) x))))
  (spawn-task/source '(lambda ()
                        (if #f custom-helper)
                        (error 'value-error "boom" 'custom-helper))
    env
    '()
    ch
  ) ;spawn-task/source
  (let ((r (chan-recv! ch 2000 #f)))
    (check (task-result-error? r) => #t)
    (check (task-result-error-tag r) => 'value-error)
    (check (task-result-error-args r) => '("boom" custom-helper))
  ) ;let
) ;let

(check-report)
