;; rendezvous
;; 无缓冲通道（make-chan 0）的配对回归测试：验证普通阻塞收发、select、
;; 非阻塞收发（chan-try-!）四种入口在「对端已挂起等待」时能够正确配对，
;; 而不是误判超时或永久阻塞。
;;
;; 语法
;; ----
;; (select ...)
;; (chan-send! ch val)
;; (chan-recv! ch)
;; (chan-try-send! ch val)
;; (chan-try-recv! ch [default])
;;
;; 参数
;; ----
;; ch : channel
;; 无缓冲通道（make-chan 0）。
;; val : any
;; 可序列化的待传输值。
;;
;; 返回值
;; ----
;; 见各入口的独立文档。
;;
;; 说明
;; ----
;; 1. 复现 worker（fiber 收发路径，无 timeout）与主会话 select / 非阻塞收发之间
;;    互不通告等待者导致的误超时与误阻塞。
;; 2. 用一个 ready 通道实现确定性的握手：worker 先确认已挂起，主会话再操作，
;;    不依赖固定 sleep 猜测 worker 调度时序。
;; 3. 全程使用无 timeout 的 chan-send!/chan-recv! 走 fiber 路径，避免切到 C++
;;    阻塞等待路径掩盖问题。
;;
;; 错误处理
;; ----
;; 对端已挂起时不应触发 timeout；详见各 case 的预期值。

(import (liii check) (liii go) (scheme time) (liii go internal scheduler))

(check-set-mode! 'report-failed)

;; -----------------------------------------------------------------------------
;; 辅助：确定性握手。worker 在挂起前向 ready 发 'ready，主会话收到 'ready
;; 后再发起操作，保证「对端已挂起等待」这一前置条件。
;; -----------------------------------------------------------------------------

(define (await-ready ready)
  ;; 等待 worker 报告就绪；给一个充裕的超时作为护栏，防止 worker 异常时
  ;; 测试永久挂死（正常路径不应触发该超时）
  (check (chan-recv! ready 30000 'not-ready) => 'ready)
) ;define

;; -----------------------------------------------------------------------------
;; Case 1：worker 用 fiber chan-send! 挂起在空通道上，主会话 select 接收
;;         预期：select 命中 recv 分支，收到 42（不应 timeout）
;; -----------------------------------------------------------------------------

(define (worker-recv-from-select ch ready)
  (chan-send! ready 'ready)
  (chan-send! ch 42)
) ;define

(let ((ch (make-chan 0)) (ready (make-chan 1)))
  (go (worker-recv-from-select ch ready))
  (await-ready ready)
  (check (select ((chan-recv! ch v) v) (timeout 5000 'timeout)) => 42)
) ;let

;; -----------------------------------------------------------------------------
;; Case 2：worker 用 fiber chan-recv! 挂起在空通道上，主会话 select 发送
;;         预期：select 命中 send 分支，返回 'sent（不应 timeout）
;; -----------------------------------------------------------------------------

(define (worker-send-to-select ch ready)
  (chan-send! ready 'ready)
  (chan-recv! ch)
) ;define

(let ((ch (make-chan 0)) (ready (make-chan 1)))
  (go (worker-send-to-select ch ready))
  (await-ready ready)
  (check (select ((chan-send! ch 42) 'sent) (timeout 5000 'timeout)) => 'sent)
) ;let

;; -----------------------------------------------------------------------------
;; Case 3 & 4：非阻塞 chan-try-recv! / chan-try-send! 与已挂起的 fiber watcher 配对。
;; 使用 %set-scheduler-idle-return! 让 fiber 挂起后调度器立即返回主线程，
;; 从而保证非阻塞操作执行时对方 watcher 已经原子地登记在通道里（零时序猜测）。
;; -----------------------------------------------------------------------------

(%set-scheduler-idle-return!)

(let ((ch (make-chan 0)) (send-done #f))
  (spawn-fiber (lambda () (chan-send! ch 42) (set! send-done #t)))
  ;; 运行调度器直到 send fiber 在空的无缓冲通道上挂起并空闲返回
  (fiber-scheduler-run!)
  (check send-done => #f)
  ;; 此时 send watcher 已携带 42 挂起，非阻塞接收必须立即取走 42
  (check (chan-try-recv! ch 'missed) => 42)
  ;; 再次进入调度器让 send fiber 消费 gate 事件完成收尾
  (fiber-scheduler-run!)
  (check send-done => #t)
) ;let

(let ((ch2 (make-chan 0)) (received #f))
  (spawn-fiber (lambda () (set! received (chan-recv! ch2))))
  (fiber-scheduler-run!)
  ;; 此时 recv watcher 已挂起，非阻塞发送必须立即成功
  (check (chan-try-send! ch2 43) => #t)
  (fiber-scheduler-run!)
  (check received => 43)
) ;let

;; 跨 worker 线程的非阻塞配对：worker 未就绪时 try-* 允许返回 default，
;; 主会话短暂重试直到 worker 挂起后即应成功（worker 一旦挂起必须能被取走/送达）。

(define (worker-blocking-recv-then-ack ch ack)
  (chan-send! ack 'alive)
  (chan-send! ack (chan-recv! ch))
) ;define

(let ((ch (make-chan 0)) (ack (make-chan 2)))
  (go (worker-blocking-recv-then-ack ch ack))
  (check (chan-recv! ack 5000) => 'alive)
  (define delivered
    (let retry
      ((i 0))
      (cond ((chan-try-send! ch 77) #t)
            ((> i 200000) #f)
            (else (retry (+ i 1)))
      ) ;cond
    ) ;let
  ) ;define
  (check delivered => #t)
  (check (chan-recv! ack 5000) => 77)
) ;let

;; -----------------------------------------------------------------------------
;; Case 5：worker 用 fiber chan-send! 挂起，主会话阻塞 chan-recv! 应收到
;;         预期：返回 42（这是已有的正常路径，作为对照）
;; -----------------------------------------------------------------------------

(let ((ch (make-chan 0)) (ready (make-chan 1)))
  (go (worker-recv-from-select ch ready))
  (await-ready ready)
  (check (chan-recv! ch 5000 'timeout) => 42)
) ;let

;; -----------------------------------------------------------------------------
;; Case 6：worker 用 fiber chan-recv! 挂起，主会话阻塞 chan-send! 应成功
;;         预期：返回 #t（这是已有的正常路径，作为对照）
;; -----------------------------------------------------------------------------

(let ((ch (make-chan 0)) (ready (make-chan 1)))
  (go (worker-send-to-select ch ready))
  (await-ready ready)
  (check (chan-send! ch 42 5000) => #t)
) ;let

;; -----------------------------------------------------------------------------
;; Case 7：复合载荷在 rendezvous 交接中保持完整（list/vector 嵌套）
;; -----------------------------------------------------------------------------

(define (worker-send-list ch ready)
  (chan-send! ready 'ready)
  (chan-send! ch '(1 2 (3 4) #(5 6)))
) ;define

(let ((ch (make-chan 0)) (ready (make-chan 1)))
  (go (worker-send-list ch ready))
  (await-ready ready)
  (check (select ((chan-recv! ch v) v)
                 (timeout 5000 'timeout)
         ) ;select
    =>
    '(1 2 (3 4) #(5 6))
  ) ;check
) ;let

;; -----------------------------------------------------------------------------
;; Case 8：worker ↔ worker 在无缓冲通道上的 rendezvous（双方均无 timeout）
;; -----------------------------------------------------------------------------

(define (worker-rv-producer ch)
  (chan-send! ch 'ping)
) ;define

(define (worker-rv-consumer ch out)
  (chan-send! out (chan-recv! ch))
) ;define

(let ((ch (make-chan 0)) (out (make-chan 1)))
  (go (worker-rv-producer ch))
  (go (worker-rv-consumer ch out))
  (check (chan-recv! out 5000 'timeout) => 'ping)
) ;let

;; -----------------------------------------------------------------------------
;; Case 9：竞争与恰好一次交付：多个接收 worker 挂在同一无缓冲通道上，
;;          主会话连续发送 N 个不同值，汇总结果必须无重复、无遗漏。
;; -----------------------------------------------------------------------------

(define (competing-receiver ch out)
  (chan-send! out (chan-recv! ch))
) ;define

(define (competing-sender ch)
  (let loop
    ((i 0))
    (when (< i 10)
      (chan-send! ch i)
      (loop (+ i 1))
    ) ;when
  ) ;let
) ;define

(define (competing-recv-worker ch out)
  ;; 每个接收 worker 收 1 个值后放入 out，共启动 10 个 worker 接收 10 个值
  (chan-send! out (chan-recv! ch))
) ;define

(let ((ch (make-chan 0)) (out (make-chan 10)))
  (let loop
    ((i 0))
    (when (< i 10)
      (go (competing-recv-worker ch out))
      (loop (+ i 1))
    ) ;when
  ) ;let
  (go (competing-sender ch))
  (let ((vals
          (let loop
            ((acc '()))
            (if (= (length acc) 10)
              acc
              (let ((v (chan-recv! out 10000 'timeout)))
                (if (eq? v 'timeout) (cons 'timeout acc) (loop (cons v acc)))
              ) ;let
            ) ;if
          ) ;let
        ) ;vals
       ) ;
    (check (length vals) => 10)
    (check (list? (member 'timeout vals)) => #f)
    ;; 每个 0..9 恰好出现一次
    (define (count-of x ls)
      (cond ((null? ls) 0)
            ((= (car ls) x) (+ 1 (count-of x (cdr ls))))
            (else (count-of x (cdr ls)))
      ) ;cond
    ) ;define
    (define each-once
      (let all-present
        ((i 0))
        (cond ((= i 10) #t)
              ((= (count-of i vals) 1) (all-present (+ i 1)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define
    (check each-once => #t)
  ) ;let
) ;let

;; -----------------------------------------------------------------------------
;; Case 10：关闭与超时语义不被破坏
;; -----------------------------------------------------------------------------

;; 挂在空的无缓冲通道上的 worker，通道关闭后 chan-recv! 返回 eof-object

(define (worker-recv-on-close ch out)
  (chan-send! out 'started)
  (chan-send! out (eof-object? (chan-recv! ch)))
) ;define

(let ((ch (make-chan 0)) (out (make-chan 2)))
  (go (worker-recv-on-close ch out))
  (check (chan-recv! out 5000) => 'started)
  (chan-close! ch)
  (check (chan-recv! out 5000) => #t)
) ;let

;; select 无接收者时仍按超时返回（不应被无关 watcher 唤醒后误报）
(let ((ch (make-chan 0)))
  (check (select ((chan-recv! ch v) v) (timeout 60 'timeout)) => 'timeout)
) ;let

;; 超时期间无人发送，超时返回后晚到的消息仍可被后续 chan-recv! 收到
(let ((ch (make-chan 0)) (out (make-chan 1)))
  (select ((chan-recv! ch v) v)
          (timeout 30 'timeout)
  ) ;select
  (go (worker-recv-from-select ch (make-chan 1)))
  (check (chan-recv! ch 5000 'timeout) => 42)
) ;let

;; -----------------------------------------------------------------------------
;; Case 11：两端都使用 select 的无缓冲 rendezvous（原生线程 select 之间直接配对）
;; -----------------------------------------------------------------------------

(define (select-rv-sender ch out val)
  (let ((res (select ((chan-send! ch val) 'sent) (timeout 8000 'send-timeout))))
    (chan-send! out (list res) 5000)
  ) ;let
) ;define

(define (select-rv-receiver ch out)
  (let ((res (select ((chan-recv! ch v) v) (timeout 8000 'recv-timeout))))
    (chan-send! out res 5000)
  ) ;let
) ;define

;; 两个 worker 各自执行 select（select 在 C++ wait-set 上阻塞 OS 线程，
;; 线程池会按需创建第二个 worker），双方都必须完成而不是双双超时。
(let ((ch (make-chan 0)) (out1 (make-chan 1)) (out2 (make-chan 1)))
  (go (select-rv-receiver ch out1))
  (go (select-rv-sender ch out2 (list 'select-rv 7 #(8 9))))
  (check (chan-recv! out1 10000 'timeout) => '(select-rv 7 #(8 9)))
  (check (chan-recv! out2 10000 'timeout) => '(sent))
) ;let

;; 反向：主会话 select 接收，worker select 发送（复合载荷）
(let ((ch (make-chan 0)) (out (make-chan 1)))
  (go (select-rv-sender ch out '(from-select #(1 2) (3 4))))
  (check (select ((chan-recv! ch v) v)
                 (timeout 8000 'timeout)
         ) ;select
    =>
    '(from-select #(1 2) (3 4))
  ) ;check
  (check (chan-recv! out 10000 'timeout) => '(sent))
) ;let

;; -----------------------------------------------------------------------------
;; Case 12：一次 select 的多个 recv 分支面对并发发送者时，恰好只有一个发送者交付成功
;; 每个 trial 用独立 channel 隔离轮次，避免下一轮 select 提前消费上一轮遗留消息。
;; -----------------------------------------------------------------------------

(define (select-eight-recv-once chans ready out)
  (chan-send! ready 'ready)
  (let ((res (select ((chan-recv! (list-ref chans 0) v) 0)
                     ((chan-recv! (list-ref chans 1) v) 1)
                     ((chan-recv! (list-ref chans 2) v) 2)
                     ((chan-recv! (list-ref chans 3) v) 3)
                     ((chan-recv! (list-ref chans 4) v) 4)
                     ((chan-recv! (list-ref chans 5) v) 5)
                     ((chan-recv! (list-ref chans 6) v) 6)
                     ((chan-recv! (list-ref chans 7) v) 7)
                     (timeout 2000 'timeout))))
    (chan-send! out res)))

(let loop ((trial 0) (both-delivered 0))
  (cond ((< trial 20)
    (let ((chans (map (lambda (i) (make-chan 0)) '(0 1 2 3 4 5 6 7)))
          (ready (make-chan 1))
          (out (make-chan 1)))
      (go (select-eight-recv-once chans ready out))
      (await-ready ready)
      (g_msleep 5)
      (let ((oks (map (lambda (ch) (chan-try-send! ch 42)) chans)))
        (chan-recv! out 2000 'no-result)
        (let cnt ((xs oks) (n 0))
          (if (null? xs)
            (begin (when (> n 1) (set! both-delivered (+ both-delivered 1)))
                   (loop (+ trial 1) both-delivered))
            (cnt (cdr xs) (+ n (if (car xs) 1 0))))))))
   (else (check both-delivered => 0))))

;; Case 13：两个 select 互相收发时，也不允许各自内部自配对导致双方都超时
(let ((c1 (make-chan 0)) (c2 (make-chan 0)) (o1 (make-chan 1)) (o2 (make-chan 1)))
  (go (select-rv-sender c1 o1 '(cross 1)))
  (go (select-rv-receiver c2 o2))
  ;; 交叉发送与接收：c1 有发送者、无接收者；c2 有接收者、无发送者
  (check (select ((chan-recv! c1 v) v) (timeout 2000 'timeout)) => '(cross 1))
  (check (select ((chan-send! c2 'ok) 'ok) (timeout 2000 'timeout)) => 'ok)
  (check (chan-recv! o1 2000 'timeout) => '(sent))
  (check (chan-recv! o2 2000 'timeout) => 'ok))

(check-report)
