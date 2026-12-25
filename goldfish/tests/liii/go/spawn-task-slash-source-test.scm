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

(import (liii check) (liii go))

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
(check-catch 'type-error (spawn-task/source '(lambda () 1) (rootlet) "not-list" ch3))
(check-catch 'type-error (spawn-task/source '(lambda () 1) (rootlet) '() "not-chan"))

;; 4. 异常回传

(define ch4 (make-chan 1))
(spawn-task/source '(lambda () (error 'value-error "boom")) (rootlet) '() ch4)
(let ((r (chan-recv! ch4 2000)))
  (check (task-result-error? r) => #t)
  (check (task-result-error-tag r) => 'value-error)
) ;let

(check-report)
