;; spawn-task
;; 将 (apply f args) 投递到后台 worker 线程执行，结果按任务结果协议
;; 送入指定 channel：(ok value) | (error tag args)。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;;
;; 参数
;; ----
;; f : procedure
;; 在 worker 中执行的过程。运行时通过 procedure-source 提取源码运输到 worker，
;; 词法自由变量中的可序列化数据会自动捕获运输，无需显式列出。
;;
;; args : list
;; 传给 f 的参数列表，元素须为可序列化的数据。
;;
;; ch : channel
;; 结果 channel，任务结束（无论正常返回还是抛出异常）后收到恰好一个结果对象。
;;
;; 返回值
;; ----
;; unspecified

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

;; 1. 基本调用

(define ch1 (make-chan 1))
(spawn-task (lambda (x) (* x x)) '(5) ch1)
(check (chan-recv! ch1 2000) => '(ok 25))

;; 2. 自动捕获词法自由变量

(define ch2 (make-chan 1))
(let ((offset 7))
  (spawn-task (lambda (x) (+ x offset)) '(1) ch2)
) ;let
(check (chan-recv! ch2 2000) => '(ok 8))

;; 3. 异常传递

(define ch3 (make-chan 1))
(spawn-task (lambda (x) (error 'value-error "boom" x)) '(42) ch3)
(check (chan-recv! ch3 2000) => '(error value-error ("boom" 42)))

;; 4. 参数类型校验

(define ch4 (make-chan 1))
(check-catch 'type-error (spawn-task 123 '(1) ch4))
(check-catch 'type-error (spawn-task (lambda (x) x) "not-a-list" ch4))
(check-catch 'type-error (spawn-task (lambda (x) x) '(1) "not-a-chan"))
(check-catch 'type-error (spawn-task display '(1) ch4))

;; 5. task-result-recv! 拆包与重抛

(define ch5 (make-chan 1))
(spawn-task (lambda (x) (+ x 1)) '(1) ch5)
(check (task-result-recv! ch5 2000) => 2)

(define ch6 (make-chan 1))
(spawn-task (lambda () (error 'value-error "boom")) '() ch6)
(check-catch 'value-error (task-result-recv! ch6 2000))

(check-report)
