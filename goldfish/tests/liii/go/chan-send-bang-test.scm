;; chan-send!
;; 向通道发送一个值。
;;
;; 语法
;; ----
;; (chan-send! ch val)
;; (chan-send! ch val timeout-ms)
;;
;; 参数
;; ----
;; ch : channel
;; 目标通道。
;;
;; val : any
;; 要发送的值。支持数字、字符串、符号、布尔、字符、列表、vector、
;; bytevector、let 以及 channel 本身（深拷贝序列化传输，支持环与共享结构）。
;; 不支持过程/闭包。
;;
;; timeout-ms : integer?
;; 可选。超时毫秒数。缺省时无限等待（Go 语义）。
;;
;; 返回值
;; ----
;; boolean
;; 发送成功返回 #t；超时返回 #f。
;;
;; 说明
;; ----
;; 1. 无 timeout 形态在通道不可写时挂起协程而非阻塞物理线程：
;;    worker 会话内让出线程取下一个任务（任务级阻塞），会话内由
;;    消费者唤醒。
;; 2. 带 timeout 形态在调度器上下文中同样挂起协程，超时返回 #f，
;;    在非调度器上下文（主会话直接调用）中阻塞物理线程等待。
;;
;; 错误处理
;; ----
;; ch 不是通道时抛出 type-error；向已关闭的通道发送抛出 value-error；
;; val 不可序列化时抛出 type-error。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

(define ch (make-chan 2))
(check (chan-send! ch 42) => #t)
(check (chan-send! ch "hello") => #t)
(check (chan-recv! ch) => 42)
(check (chan-recv! ch) => "hello")

;; 缓冲满时带超时发送，超时返回 #f

(define ch-full (make-chan 1))
(chan-send! ch-full 'a)
(check (chan-send! ch-full 'b 50) => #f)
(check (chan-recv! ch-full) => 'a)
(check (chan-send! ch-full 'b 50) => #t)

;; 向已关闭通道发送抛出 value-error

(define ch-closed (make-chan 1))
(chan-close! ch-closed)
(check-catch 'value-error (chan-send! ch-closed 1))

;; 参数类型错误
(check-catch 'type-error (chan-send! "not-a-chan" 1))
;; 不可序列化的值（过程）
(check-catch 'type-error (chan-send! ch (lambda (x) x)))

;; 缓冲满时无 timeout 发送挂起协程，同会话另一 fiber 消费后唤醒

(define ch-block (make-chan 1))
(chan-send! ch-block "old")

(define order '())
(spawn-fiber (lambda () (chan-send! ch-block "new") (set! order (cons 'send-done order)))
) ;spawn-fiber
(spawn-fiber (lambda () (chan-recv! ch-block) (set! order (cons 'recv-done order)))
) ;spawn-fiber
(fiber-scheduler-run!)
(check (car order) => 'send-done)
(check (chan-recv! ch-block) => "new")

;; 缓冲满时多个后台发送者竞争同一缓冲位：复合载荷恰好交付一次且完整

(define (compete-send ch i done)
  (chan-send! ch (list 'item i (vector i (* i 2))))
  (chan-send! done i)
) ;define

(let ((ch-cap (make-chan 1)) (done (make-chan 20)) (items '()))
  (chan-send! ch-cap 'init)
  (let loop
    ((i 0))
    (when (< i 20)
      (go (compete-send ch-cap i done))
      (loop (+ i 1))
    ) ;when
  ) ;let
  (let loop
    ((k 0))
    (when (< k 21)
      (set! items (cons (chan-recv! ch-cap 5000 'timeout) items))
      (loop (+ k 1))
    ) ;when
  ) ;let
  (check (length items) => 21)
  (check (pair? (member 'timeout items)) => #f)
  (check (member 'init items) => '(init))
  (let check-all
    ((k 0) (ok #t))
    (if (< k 20)
      (let* ((target (list 'item k (vector k (* k 2)))) (pos (member target items)))
        (check-all (+ k 1) (and ok (pair? pos) (not (member target (cdr pos)))))
      ) ;let*
      (check ok => #t)
    ) ;if
  ) ;let
  (let loop
    ((k 0))
    (when (< k 20)
      (chan-recv! done 5000)
      (loop (+ k 1))
    ) ;when
  ) ;let
) ;let

;; 缓冲满时挂起的后台发送者在通道关闭后收到 value-error，不写入已关闭通道

(define (close-send-worker ch out)
  (chan-send! out 'started)
  (chan-send! out
    (catch #t (lambda () (chan-send! ch 'never)) (lambda (tag args) tag))
  ) ;chan-send!
) ;define

(let ((ch-cl (make-chan 1)) (out (make-chan 2)))
  (chan-send! ch-cl 'full)
  (go (close-send-worker ch-cl out))
  (check (chan-recv! out 5000) => 'started)
  (chan-close! ch-cl)
  (check (chan-recv! out 5000) => 'value-error)
  (check (chan-recv! ch-cl 100 'empty) => 'full)
) ;let

(check-report)
