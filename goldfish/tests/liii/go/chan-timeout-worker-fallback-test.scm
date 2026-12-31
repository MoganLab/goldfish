;; chan-recv! / chan-send! (带 timeout)
;; worker 会话（idle-return）下带 timeout 的 chan 操作回退阻塞 C 原语的回归测试。
;;
;; v18.11.91 由 #2036 引入：带 timeout 的 chan-recv! / chan-send! 在调度器上下文
;; 一律走 %fiber-select 协程级挂起。worker 会话（%set-scheduler-idle-return!）
;; 下调度器空闲即返回 C++ 层，挂起的 fiber 其所属调度器帧已结束，后续任务或
;; %drain-suspended! 在另一任务帧上恢复 continuation，导致挂起点之前的代码被
;; 重放，dynamic-wind 收尾被提前执行。gfcode TUI 的 bash 工具因此对子进程发出
;; SIGKILL，报 `gfsh execution error: Command exited with code 137`。
;;
;; 语法
;; ----
;; (chan-recv! ch timeout-ms [default])
;; (chan-send! ch val timeout-ms)
;;
;; 参数
;; ----
;; ch : channel
;; timeout-ms : integer? 超时毫秒数，0 表示非阻塞。
;; default : any 超时返回的默认值。
;; val : any 发送载荷。
;;
;; 返回值
;; ----
;; chan-recv! 返回接收值、超时的 default 或关闭时的 eof-object；
;; chan-send! 返回 #t（成功）或 #f（超时），向已关闭通道发送抛 value-error。
;;
;; 说明
;; ----
;; 本测试验证修复后契约：worker 会话下带 timeout 的 chan-recv! / chan-send!
;; 回退阻塞 C 原语（g_chan-recv! / g_chan-send!），物理阻塞当前线程，
;; 不挂起协程、不让调度器提前返回、不跨任务帧重放 continuation、
;; dynamic-wind 收尾恰好执行一次且不提前执行。
;; 覆盖超时 / 投递 / 关闭 / timeout-ms = 0 边界。

(import (liii check)
  (scheme time)
  (liii go)
  (liii go internal scheduler)
  (liii go internal channel))

(check-set-mode! 'report-failed)

;; 启用 worker 会话语义：调度器空闲即返回 C++ 层，不 park 线程。
;; 修复前此模式下 timeout chan 操作会协程级挂起并跨帧重放；修复后回退阻塞。
(%set-scheduler-idle-return!)

;; worker 会话的内部 gate，用于断言无残留事件。
(define test-gate (let-ref (funclet %fiber-chan-recv!) '*gate*))

(define (drain-test-gate)
  (let loop
    ((n 0))
    (if (g_gate-try-wait test-gate) (loop (+ n 1)) n)
  ) ;let
) ;define

;; ----------------------------------------------------------------------
;; 1. 投递：缓冲通道预投递值，阻塞接收立即命中，fiber 不挂起，无 gate 事件
(let ((ch (make-chan 1)) (got #f))
  (drain-test-gate)
  (chan-try-send! ch 'delivered)
  (let ((done #f))
    (%run-worker-task
      (lambda () (set! got (chan-recv! ch 5000 'to)) (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check got => 'delivered)
  (check (drain-test-gate) => 0)
) ;let

;; 2. 超时：空通道短超时返回 default，阻塞物理线程而非挂起协程
(let ((ch (make-chan 0)) (got #f) (t0 (g_now-ms)) (elapsed 0))
  (drain-test-gate)
  (let ((done #f))
    (%run-worker-task
      (lambda ()
        (set! got (chan-recv! ch 60 'to))
        (set! elapsed (- (g_now-ms) t0))
        (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check got => 'to)
  (check (>= elapsed 50) => #t)
  (check (drain-test-gate) => 0)
) ;let

;; 3. 超时：无缓冲通道无接收者短超时返回 #f，阻塞物理线程而非挂起协程
(let ((ch (make-chan 0)) (got #f) (t0 (g_now-ms)) (elapsed 0))
  (drain-test-gate)
  (let ((done #f))
    (%run-worker-task
      (lambda ()
        (set! got (chan-send! ch 'x 60))
        (set! elapsed (- (g_now-ms) t0))
        (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check got => #f)
  (check (>= elapsed 50) => #t)
  (check (drain-test-gate) => 0)
) ;let

;; 4. 关闭：阻塞接收命中关闭，返回 eof-object
(let ((ch (make-chan 0)) (got 'unset))
  (drain-test-gate)
  (chan-close! ch)
  (let ((done #f))
    (%run-worker-task
      (lambda () (set! got (chan-recv! ch 5000 'to)) (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check (eof-object? got) => #t)
  (check (drain-test-gate) => 0)
) ;let

;; 5. timeout-ms = 0：非阻塞立即返回 default（空通道）
(let ((ch (make-chan 0)) (got 'unset))
  (drain-test-gate)
  (let ((done #f))
    (%run-worker-task
      (lambda () (set! got (chan-recv! ch 0 'empty)) (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check got => 'empty)
  (check (drain-test-gate) => 0)
) ;let

;; 6. timeout-ms = 0：非阻塞立即返回 #f（无接收者）
(let ((ch (make-chan 0)) (got 'unset))
  (drain-test-gate)
  (let ((done #f))
    (%run-worker-task
      (lambda () (set! got (chan-send! ch 'x 0)) (set! done #t))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #t)
  ) ;let
  (check got => #f)
  (check (drain-test-gate) => 0)
) ;let

;; 7. dynamic-wind 收尾恰好执行一次且不提前执行：
;;    任务体在 chan 操作（阻塞，不挂起）后完成，after-thunk 必须在 body
;;    返回后才执行，且只执行一次。修复前 fiber 挂起后调度器返回 C++，
;;    跨帧恢复会提前或重复触发 wind after。
(let ((ch (make-chan 1)) (order '()) (after-count 0) (body-seen #f))
  (drain-test-gate)
  (chan-try-send! ch 'seed) ; 缓冲有值，recv 立即返回，body 顺序执行
  (let ((done #f))
    (%run-worker-task
      (lambda ()
        (dynamic-wind
          (lambda () (set! order (cons 'before order)))
          (lambda ()
            (let ((v (chan-recv! ch 5000 'to)))
              (set! body-seen v)
              (set! order (cons (list 'got v) order))
              v))
          (lambda ()
            (set! after-count (+ after-count 1))
            (set! order (cons 'after order)))))
      (lambda (tag args) (set! done #t))
    ) ;%run-worker-task
    (check done => #f)
  ) ;let
  (check body-seen => 'seed)
  (check after-count => 1)
  ;; order 以 cons 头插，reverse 后为执行顺序：before、(got seed)、after
  (check (reverse order) => '(before (got seed) after))
  (check (drain-test-gate) => 0)
) ;let

;; 8. 跨帧不重放：连续两个独立 worker 任务，第二个任务的 chan 操作结果
;;    不受第一个任务挂起状态影响。修复前第一个任务若挂起，其 continuation
;;    会在第二个任务的帧上被唤醒重放，污染状态。
(let ((ch (make-chan 0)) (acc '()))
  (drain-test-gate)
  ;; 任务一：阻塞接收，超时返回，写 'task1-done
  (%run-worker-task
    (lambda ()
      (chan-recv! ch 40 'to)
      (set! acc (cons 'task1-done acc)))
    (lambda (tag args) #f))
  ;; 任务二：独立接收，结果只应反映自身，不应被任务一的 continuation 污染
  (%run-worker-task
    (lambda ()
      (set! acc (cons 'task2-done acc)))
    (lambda (tag args) #f))
  (check acc => '(task2-done task1-done))
  (check (drain-test-gate) => 0)
) ;let

(check-report)
