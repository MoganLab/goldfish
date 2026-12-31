;; %fiber-select
;; 协程级 select 的 gate 唤醒生命周期与并发唤醒可靠性回归测试。
;;
;; 语法
;; ----
;; (%fiber-select recv-chs send-pairs timeout-ms)
;;
;; 参数
;; ----
;; recv-chs : list
;; 接收分支的通道列表。
;; send-pairs : list
;; 发送分支的 (channel . value) 对列表。
;; timeout-ms : integer
;; 超时毫秒数，-1 表示无限等待，0 表示非阻塞。
;;
;; 返回值
;; ----
;; vector | #f
;; 命中接收返回 #(0 idx value)，命中发送返回 #(1 idx)，超时返回 #f。
;;
;; 说明
;; ----
;; 通过 %set-scheduler-idle-return! 与 g_gate-try-wait 非阻塞检查 gate 队列，
;; 断言挂起与唤醒后无残留 gate 事件；并发用例使用有界预算避免丢失唤醒时死锁。
(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)
(%set-scheduler-idle-return!)

(define test-gate (let-ref (funclet %fiber-select) '*gate*))

(define (drain-test-gate)
  (let loop
    ((n 0))
    (if (g_gate-try-wait test-gate) (loop (+ n 1)) n)
  ) ;let
) ;define

(define (run-one-fiber thunk)
  (spawn-fiber thunk)
  (fiber-scheduler-run!)
) ;define

(define (wait-until pred budget-ms)
  (let ((t0 (g_now-ms)))
    (let loop
      ()
      (cond ((pred) #t)
            ((>= (- (g_now-ms) t0) budget-ms) #f)
            (else (fiber-scheduler-run!) (g_msleep 1) (loop))
      ) ;cond
    ) ;let
  ) ;let
) ;define

;; 断言不依赖 sleep；并发测试使用有界超时护栏，丢失唤醒时返回超时而非死锁。

;; 1. 接收与发送挂起后经探测完成，不遗留额外 gate 事件
(let ((ch (make-chan 1)) (got #f) (runs 0))
  (drain-test-gate)
  (run-one-fiber
    (lambda () (set! got (%fiber-select (list ch) '() -1)) (set! runs (+ runs 1)))
  ) ;run-one-fiber
  (check got => #f)
  (check (drain-test-gate) => 0)
  (check (chan-try-send! ch '(hello select)) => #t)
  (fiber-scheduler-run!)
  (check (vector-ref got 2) => '(hello select))
  (check runs => 1)
  (check (drain-test-gate) => 0)
) ;let

(let ((ch (make-chan 1)) (got #f))
  (drain-test-gate)
  (chan-send! ch 'seed)
  (run-one-fiber
    (lambda () (set! got (%fiber-select '() (list (cons ch 'next)) -1)))
  ) ;run-one-fiber
  (check got => #f)
  (check (chan-try-recv! ch) => 'seed)
  (fiber-scheduler-run!)
  (check (vector-ref got 0) => 1)
  (check (chan-try-recv! ch) => 'next)
  (let loop
    ((i 0))
    (when (< i 10)
      (chan-try-send! ch i)
      (chan-try-recv! ch 'miss)
      (loop (+ i 1))
    ) ;when
  ) ;let
  (check (drain-test-gate) => 0)
) ;let

;; 2. 正常交付后越过原超时截止时间，旧定时器不再产生唤醒或改变结果
(let ((ch (make-chan 1)) (got #f) (runs 0))
  (drain-test-gate)
  (run-one-fiber
    (lambda () (set! got (%fiber-select (list ch) '() 150)) (set! runs (+ runs 1)))
  ) ;run-one-fiber
  (chan-try-send! ch 'fast)
  (fiber-scheduler-run!)
  (check (vector-ref got 2) => 'fast)
  (g_msleep 200)
  (fiber-scheduler-run!)
  (check (vector-ref got 2) => 'fast)
  (check runs => 1)
  (check (drain-test-gate) => 0)
) ;let

;; 3. worker 会话（idle-return）下带 timeout 的 chan-recv! / chan-send! 回退阻塞 C 原语，
;;    不挂起协程、不让 fiber-scheduler-run! 提前返回、不遗留 gate 事件。
;;    回退理由：idle-return 会话调度器空闲即返回 C++ 层，fiber 挂起后其所属
;;    调度器帧已结束，跨任务帧恢复 continuation 会重放挂起点之前的代码
;;    （v18.11.91 由 #2036 引入，gfcode bash 工具因此报 exit code 137）。
(let ((ch (make-chan 1)) (got #f) (returned-early #f))
  (drain-test-gate)
  (chan-try-send! ch 'timed-hello)
  ;; 缓冲通道已有值：g_chan-recv! 立即返回，fiber 不挂起，scheduler 不提前返回
  (run-one-fiber (lambda () (set! got (chan-recv! ch 5000 'timeout)) (set! returned-early #f))
  ) ;run-one-fiber
  (check got => 'timed-hello)
  (check (drain-test-gate) => 0)
) ;let
(let ((ch (make-chan 1)) (got #f))
  (drain-test-gate)
  (chan-try-send! ch 'seed)
  ;; 先腾空缓冲位，使 g_chan-send! 能立即成功而不阻塞
  (check (chan-try-recv! ch) => 'seed)
  (run-one-fiber (lambda () (set! got (chan-send! ch 'timed-send 5000))))
  (check got => #t)
  (check (chan-try-recv! ch) => 'timed-send)
  (check (drain-test-gate) => 0)
) ;let
;; 超时边界：空通道短超时，g_chan-recv! 阻塞到点返回 default，fiber 不挂起
(let ((ch (make-chan 0)) (got #f))
  (drain-test-gate)
  (run-one-fiber (lambda () (set! got (chan-recv! ch 40 'to))))
  (check got => 'to)
  (check (drain-test-gate) => 0)
) ;let
;; 超时边界：无缓冲通道无接收者短超时，g_chan-send! 阻塞到点返回 #f
(let ((ch (make-chan 0)) (got #f))
  (drain-test-gate)
  (run-one-fiber (lambda () (set! got (chan-send! ch 'x 40))))
  (check got => #f)
  (check (drain-test-gate) => 0)
) ;let

;; 4. 两个 select 协程竞争共享分支，各自只交付一次且完成后无残留事件
(let ((ch (make-chan 0)) (ca (make-chan 1)) (cb (make-chan 1)) (got-a #f) (got-b #f))
  (drain-test-gate)
  (spawn-fiber
    (lambda ()
      (set! got-a
        (select ((chan-recv! ca v) v)
                ((chan-recv! ch v) v)
                (timeout 5000 'timeout)
        ) ;select
      ) ;set!
    ) ;lambda
  ) ;spawn-fiber
  (spawn-fiber
    (lambda ()
      (set! got-b
        (select ((chan-recv! cb v) v)
                ((chan-recv! ch v) v)
                (timeout 5000 'timeout)
        ) ;select
      ) ;set!
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (drain-test-gate)
  (chan-try-send! ch 'first)
  (fiber-scheduler-run!)
  (check (or (and (equal? got-a 'first) (eq? got-b #f))
           (and (equal? got-b 'first) (eq? got-a #f))
         ) ;or
    =>
    #t
  ) ;check
  (chan-try-send! ch 'second)
  (fiber-scheduler-run!)
  (chan-try-send! ca 'noise)
  (chan-try-send! cb 'noise)
  (check (or (and (equal? got-a 'first) (equal? got-b 'second))
           (and (equal? got-b 'first) (equal? got-a 'second))
         ) ;or
    =>
    #t
  ) ;check
  (check (drain-test-gate) => 0)
) ;let

;; 通用后台动作 worker：对每个 job=(target . spin) 执行 close 或 send 后回 ack

(define (fs-op-worker mode cmd-ch ack-ch)
  (let loop
    ()
    (let ((job (chan-recv! cmd-ch)))
      (if (pair? job)
        (begin
          (let spin
            ((i (cdr job)))
            (when (> i 0)
              (spin (- i 1))
            ) ;when
          ) ;let
          (if (eq? mode 'close)
            (chan-close! (car job))
            (chan-send! (car job) 'payload 5000)
          ) ;if
          (chan-send! ack-ch 'done 5000)
          (loop)
        ) ;begin
        (chan-send! ack-ch 'exit 5000)
      ) ;if
    ) ;let
  ) ;let
) ;define

;; 5. 并发关闭通道不丢失唤醒：协程 select 在超时护栏内读到 eof-object
(let* ((cmd-ch (make-chan 32)) (done-ch (make-chan 32)) (timeout-count 0) (stale 0))
  (drain-test-gate)
  (go (fs-op-worker 'close cmd-ch done-ch))
  (let loop
    ((k 0))
    (when (< k 100)
      (let ((target (make-chan 0)) (result #f) (done #f))
        (run-one-fiber
          (lambda ()
            (set! result (select ((chan-recv! target v) v) (timeout 1000 'timeout)))
            (set! done #t)
          ) ;lambda
        ) ;run-one-fiber
        (chan-send! cmd-ch (cons target 0) 5000)
        (wait-until (lambda () done) 3000)
        (unless done
          (set! timeout-count (+ timeout-count 1))
        ) ;unless
        (check (eof-object? result) => #t)
        (fiber-scheduler-run!)
        (set! stale (+ stale (drain-test-gate)))
        (check (chan-recv! done-ch 5000 #f) => 'done)
        (loop (+ k 1))
      ) ;let
    ) ;when
  ) ;let
  (chan-send! cmd-ch 'stop 5000)
  (check (chan-recv! done-ch 5000 #f) => 'exit)
  (check timeout-count => 0)
  (check stale => 0)
) ;let*

;; 6. 并发消息投递不丢失唤醒：无缓冲与缓冲通道上消息恰好被接收一次
(let* ((cmd-ch (make-chan 32)) (ready-ch (make-chan 32)) (stale 0))
  (drain-test-gate)
  (go (fs-op-worker 'send cmd-ch ready-ch))
  (let loop
    ((k 0))
    (when (< k 100)
      (let ((ch (make-chan (if (even? k) 1 0))) (recv-count 0) (got #f))
        (spawn-fiber
          (lambda ()
            (set! got
              (select
               ((chan-recv! ch v) (begin (set! recv-count (+ recv-count 1)) v))
               (timeout 1000 'timeout)
              ) ;select
            ) ;set!
          ) ;lambda
        ) ;spawn-fiber
        (if (even? k) (chan-send! cmd-ch (cons ch 0) 5000))
        (fiber-scheduler-run!)
        (if (odd? k) (chan-send! cmd-ch (cons ch 0) 5000))
        (wait-until (lambda () (not (eq? got #f))) 3000)
        (check got => 'payload)
        (check recv-count => 1)
        (check (chan-recv! ready-ch 5000 #f) => 'done)
        (check (chan-try-recv! ch 'empty) => 'empty)
        (fiber-scheduler-run!)
        (set! stale (+ stale (drain-test-gate)))
        (loop (+ k 1))
      ) ;let
    ) ;when
  ) ;let
  (chan-send! cmd-ch 'stop 5000)
  (check (chan-recv! ready-ch 5000 #f) => 'exit)
  (check stale => 0)
) ;let*

(check-report)
