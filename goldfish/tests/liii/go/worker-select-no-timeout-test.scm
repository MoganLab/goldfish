;; select
;; 无 timeout 的 select 协程级挂起回归测试：select 未就绪时挂起当前 fiber，
;; 让出执行权给同会话其他 fiber，而不是阻塞物理线程。
;;
;; 语法
;; ----
;; (select ((chan-recv! ch v) body ...) ((chan-send! ch val) body ...))
;;
;; 参数
;; ----
;; ch : channel
;; 参与 select 的通道（有缓冲或无缓冲）。
;;
;; val : any
;; 发送分支的载荷表达式，仅在 select 开始时求值一次。
;;
;; 返回值
;; ----
;; any
;; 命中分支的执行结果；recv 命中关闭且排空的通道时返回 eof-object。
;;
;; 说明
;; ----
;; 本测试使用 %set-scheduler-idle-return! 让调度器在 fiber 挂起后立即返回，
;; 从而确定性地验证「select 挂起的是协程而非物理线程」，不依赖 sleep 或线程数。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

(%set-scheduler-idle-return!)

;; 1. 无缓冲通道上的 select recv 挂起协程，同会话后续 fiber 发送后唤醒

(let ((ch (make-chan 0)) (order '()))
  (spawn-fiber
    (lambda ()
      (set! order (cons (select ((chan-recv! ch v) v)) order))
      (set! order (cons 'recv-done order))
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  ;; select 挂起后调度器能继续执行后续代码，说明物理线程未被阻塞
  (check order => '())
  (spawn-fiber
    (lambda ()
      (chan-send! ch 'payload)
      (set! order (cons 'send-done order))
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check (car order) => 'recv-done)
  (check (cdr order) => '(payload send-done))
) ;let

;; 2. 两个协程分别在无缓冲通道上 select send 与 select recv，互相配对交付

(let ((ch (make-chan 0)) (got-send #f) (got-recv #f))
  (spawn-fiber
    (lambda ()
      (select ((chan-send! ch '(list 1 2 #(3 4))) (set! got-send 'sent)))
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check got-send => #f)
  (spawn-fiber
    (lambda ()
      (select ((chan-recv! ch v) (set! got-recv v)))
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check got-send => 'sent)
  (check got-recv => '(list 1 2 #(3 4)))
) ;let

;; 3. 有缓冲通道满时 select send 挂起协程，接收腾出空间后恰好发送一次

(let ((ch (make-chan 1)) (sent-count 0))
  (chan-send! ch 'seed)
  (spawn-fiber
    (lambda ()
      (select ((chan-send! ch '(nested (1 2))) (set! sent-count (+ sent-count 1))))
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check sent-count => 0)
  (check (chan-try-recv! ch 'miss) => 'seed)
  (fiber-scheduler-run!)
  (check sent-count => 1)
  (check (chan-try-recv! ch 'miss) => '(nested (1 2)))
  (check (chan-try-recv! ch 'miss) => 'miss)
  ;; 完成后的旧 watcher 不得再产生副作用
  (let loop ((i 0))
    (when (< i 10)
      (chan-try-send! ch i)
      (chan-try-recv! ch 'miss)
      (loop (+ i 1))
    ) ;when
  ) ;let
  (check sent-count => 1)
) ;let

;; 4. 多分支 select 在等待后命中关闭分支（eof-object），其余分支不被触发

(let ((ch1 (make-chan 1)) (ch2 (make-chan 1)) (res #f))
  (spawn-fiber
    (lambda ()
      (set! res
        (select ((chan-recv! ch1 v) (list 'ch1 v))
                ((chan-recv! ch2 v) (list 'ch2 v))
        ) ;select
      ) ;set!
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check res => #f)
  (chan-close! ch1)
  (fiber-scheduler-run!)
  (check (and (pair? res) (eq? (car res) 'ch1) (eof-object? (cadr res))) => #t)
  ;; 另一分支之后仍可用于普通收发
  (check (chan-try-send! ch2 'after) => #t)
  (check (chan-try-recv! ch2 'miss) => 'after)
) ;let

;; 5. 并发竞争：多个 select recv 协程挂在不同 channel 上，逐个投递恰好唤醒对应一个

(let ((ca (make-chan 0))
      (cb (make-chan 0))
      (out-a '())
      (out-b '())
     ) ;
  (let loop ((i 0))
    (when (< i 4)
      (let ((tag i))
        (spawn-fiber
          (lambda ()
            (select ((chan-recv! ca v) (set! out-a (cons (+ tag (* 10 v)) out-a)))
                    ((chan-recv! cb v) (set! out-b (cons (+ tag (* 10 v)) out-b)))
            ) ;select
          ) ;lambda
        ) ;spawn-fiber
      ) ;let
      (loop (+ i 1))
    ) ;when
  ) ;let
  (fiber-scheduler-run!)
  (check (length out-a) => 0)
  (check (length out-b) => 0)
  (let loop ((k 1))
    (when (<= k 2)
      (chan-try-send! ca k)
      (loop (+ k 1))
    ) ;when
  ) ;let
  (fiber-scheduler-run!)
  (check (length out-a) => 2)
  (check (length out-b) => 0)
  ;; 剩下的协程继续挂在原 select 上，cb 投递后全部被唤醒且不重复收 ca
  (let loop ((k 1))
    (when (<= k 6)
      (chan-try-send! cb (+ k 100))
      (loop (+ k 1))
    ) ;when
  ) ;let
  (fiber-scheduler-run!)
  (check (length out-a) => 2)
  (check (length out-b) => 2)
) ;let

(check-report)
