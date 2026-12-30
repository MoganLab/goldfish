;; chan-recv!
;; 带 timeout 的 chan-recv! 与 chan-send! 协程级挂起回归测试：在单 worker 或
;; 多 worker 下都不阻塞物理线程，超时、投递、关闭之间保持原协议与恰好一次交付。
;;
;; 语法
;; ----
;; (chan-recv! ch timeout-ms [default])
;; (chan-send! ch val timeout-ms)
;;
;; 参数
;; ----
;; ch : channel
;; 目标通道。
;;
;; timeout-ms : integer?
;; 超时毫秒数；0 表示非阻塞立即返回。
;;
;; default : any
;; 接收超时时返回的默认值（缺省为 'timeout）。
;;
;; val : any
;; 发送载荷。
;;
;; 返回值
;; ----
;; any
;; chan-recv! 返回接收值、超时的 default 或关闭时的 eof-object；
;; chan-send! 返回 #t（成功）或 #f（超时），向已关闭通道发送抛 value-error。
;;
;; 说明
;; ----
;; 覆盖原 C++ 阻塞等待路径迁移到 fiber 调度器后的超时、关闭、无缓冲交接语义。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

;; 1. 单 worker 并行超时：同一 worker 上 4 个 120ms 超时接收与 4 个 120ms 超时发送
;;    总耗时应在 ~120-400ms 量级，而不是串行阻塞的 8*120 = 960ms+。

;; 避免自由变量运输歧义，超时时间直接内联常量

(define (ct-recv-timeout ch out tag)
  (let ((t0 (g_now-ms)))
    (let ((r (chan-recv! ch 150 'timeout-default)))
      (chan-send! out (list tag r (- (g_now-ms) t0)) 5000)
    ) ;let
  ) ;let
) ;define

(define (ct-send-timeout ch out tag)
  (let ((t0 (g_now-ms)))
    (let ((r (chan-send! ch (list 'blocked tag) 150)))
      (chan-send! out (list tag r (- (g_now-ms) t0)) 5000)
    ) ;let
  ) ;let
) ;define

(define (ct-wall-ms ch out)
  (let ((t0 (g_now-ms)))
    (let loop
      ((i 0) (res '()))
      (if (= i 8)
        (list (- (g_now-ms) t0) res)
        (loop (+ i 1) (cons (chan-recv! out 5000 'timeout) res))
      ) ;if
    ) ;let
  ) ;let
) ;define

(let ((empty-ch (make-chan 0)) (full-ch (make-chan 1)) (out (make-chan 16)))
  (chan-send! full-ch 'occupied)
  (let loop
    ((i 0))
    (when (< i 4)
      (go (ct-recv-timeout empty-ch out i))
      (go (ct-send-timeout full-ch out (+ 10 i)))
      (loop (+ i 1))
    ) ;when
  ) ;let
  (let* ((timed (ct-wall-ms empty-ch out)) (wall (car timed)) (results (cadr timed)))
    ;; 8 个超时同时挂起，总墙钟时间远小于串行 8*150=1200ms
    (check (< wall 900) => #t)
    (check (length results) => 8)
    (check
      (let cnt
        ((rs results) (n 0))
        (if (null? rs)
          n
          (let ((r (cadar rs)))
            (cnt (cdr rs) (+ n (if (or (eq? r 'timeout-default) (eq? r #f)) 1 0)))
          ) ;let
        ) ;if
      ) ;let
      =>
      8
    ) ;check
  ) ;let*
) ;let

;; 2. 超时后通道仍可正常收发，迟到消息不丢失，发送超时未写入半条数据

(let ((ch (make-chan 1)))
  (check (chan-send! ch 'kept 100) => #t)
  (check (chan-send! ch 'dropped 50) => #f)
  (check (chan-recv! ch 100) => 'kept)
  (check (chan-recv! ch 50 'def) => 'def)
  ;; 超时期间无数据，随后迟到发送仍能被下一次接收拿到（用显式握手保证时序，
  ;; 不用固定 sleep，避免 CI 高负载下发送者提前完成）
  (define (ct-late ch go-signal ready-signal)
    (chan-recv! go-signal 5000)
    (chan-send! ch 'late-value 1000)
    (chan-send! ready-signal 'done 5000)
  ) ;define
  (let ((go-ch (make-chan 1)) (ready-ch (make-chan 1)))
    (go (ct-late ch go-ch ready-ch))
    (check (chan-recv! ch 20 'too-early) => 'too-early)
    (chan-send! go-ch 'go 1000)
    (check (chan-recv! ready-ch 3000 'missed-ready) => 'done)
    (check (chan-recv! ch 2000 'missed) => 'late-value))
  ;; 无缓冲通道发送超时后，对端不应收到幽灵消息
  (let ((rv (make-chan 0)))
    (check (chan-send! rv 'ghost 40) => #f)
    (check (chan-try-recv! rv 'empty) => 'empty)
  ) ;let
) ;let

;; 3. 带 timeout 接收遇关闭返回 eof-object；挂起中的接收遇关闭被唤醒返回 eof-object

(define (ct-closed-wait-recv ch out)
  (chan-send! out 'ready 5000)
  (let ((r (chan-recv! ch 3000 'timeout)))
    (chan-send! out (if (eof-object? r) 'got-eof r) 5000)
  ) ;let
) ;define

(define (ct-closed-wait-send ch out)
  (chan-send! out 'ready 5000)
  (let ((r (catch #t (lambda () (chan-send! ch 'never 3000)) (lambda (tag args) tag))))
    (chan-send! out r 5000)
  ) ;let
) ;define

(let ((ch (make-chan 1)) (out (make-chan 2)))
  (chan-close! ch)
  (check (eof-object? (chan-recv! ch 1000)) => #t)
  (check-catch 'value-error (chan-send! ch 1 1000))
) ;let

(let ((ch (make-chan 0)) (out (make-chan 4)))
  (go (ct-closed-wait-recv ch out))
  (check (chan-recv! out 3000) => 'ready)
  (chan-close! ch)
  (check (chan-recv! out 3000) => 'got-eof)
) ;let

(let ((ch (make-chan 1)) (out (make-chan 4)))
  (chan-send! ch 'full)
  (go (ct-closed-wait-send ch out))
  (check (chan-recv! out 3000) => 'ready)
  (chan-close! ch)
  (check (chan-recv! out 3000) => 'value-error)
) ;let

;; 4. 单 worker 下无缓冲 rendezvous：超时发送与超时接收彼此配对成功

(define (ct-rv-recv ch out)
  (chan-send! out (chan-recv! ch 3000 'recv-failed) 5000)
) ;define

(define (ct-rv-send ch out)
  (chan-send! out (chan-send! ch '(rv ok) 3000) 5000)
) ;define

(let loop
  ((trial 0) (bad 0))
  (if (= trial 8)
    (check bad => 0)
    (let ((ch (make-chan 0)) (out (make-chan 2)))
      (go (ct-rv-recv ch out))
      (go (ct-rv-send ch out))
      (let ((r1 (chan-recv! out 5000 'timeout)) (r2 (chan-recv! out 5000 'timeout)))
        (let ((ok
                (and (or (equal? r1 '(rv ok)) (equal? r2 '(rv ok)))
                  (or (eq? r1 #t) (eq? r2 #t))
                ) ;and
              ) ;ok
             ) ;
          (loop (+ trial 1) (+ bad (if ok 0 1)))
        ) ;let
      ) ;let
    ) ;let
  ) ;if
) ;let

(check-report)
