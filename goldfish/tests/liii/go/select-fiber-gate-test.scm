;; select
;; 协程级 select 的 gate 绑定契约测试：并发关闭/投递先于 gate 绑定时仍须唤醒，
;; 唤醒恰好一次且 watcher id 与传入值一致，完成后不遗留事件。
;;
;; 语法
;; ----
;; (select ((chan-recv! ch v) body ...) (timeout ms body ...))
;;
;; 参数
;; ----
;; ch : channel
;; 参与 select 的通道。
;; ms : integer
;; 超时毫秒数护栏。
;;
;; 返回值
;; ----
;; any
;; select 命中分支的执行结果；超时返回 timeout 分支结果。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

(define (gate-next-id gate budget-ms)
  (let ((t0 (g_now-ms)))
    (let loop ()
      (let ((id (g_gate-try-wait gate)))
        (cond (id id)
              ((>= (- (g_now-ms) t0) budget-ms) 'timeout)
              (else (g_msleep 1) (loop)))))))

(define (fs-op-worker mode cmd-ch ack-ch)
  (let loop ()
    (let ((job (chan-recv! cmd-ch)))
      (if (pair? job)
        (begin
          (let spin ((i (cdr job))) (when (> i 0) (spin (- i 1))))
          (if (eq? mode 'close) (chan-close! (car job)) (chan-send! (car job) 'payload 5000))
          (chan-send! ack-ch 'done 5000)
          (loop))
        (chan-send! ack-ch 'exit 5000)))))

(define (result-recv-value result)
  (and (vector? result) (= (vector-ref result 0) 0) (vector-ref result 2)))

;; 7-8. gate 延迟绑定契约：close / send 先于 gate 绑定发生仍须唤醒对应 id，且无重复事件

(define fs-dummy-chans
  (let loop
    ((i 400) (acc '()))
    (if (= i 0) acc (loop (- i 1) (cons (make-chan 1) acc)))
  ) ;let
) ;define

(define (test-gate-binding mode cap trials spin-base spin-span expected)
  (let* ((cmd-ch (make-chan 16)) (ack-ch (make-chan 16)) (lost 0) (bad-result 0))
    (go (fs-op-worker mode cmd-ch ack-ch))
    (let loop
      ((k 0))
      (when (< k trials)
        (let ((target (make-chan cap)) (gate (g_make-gate)))
          (chan-send! cmd-ch
            (cons target (+ spin-base (modulo (* k 7919) spin-span)))
            5000
          ) ;chan-send!
          (let ((op (g_select-op (cons target fs-dummy-chans) '() -1 gate 1)))
            (if (pair? op)
              (begin
                (unless (eq? (chan-recv! ack-ch 5000 #f) 'done)
                  (set! lost (+ lost 1))
                ) ;unless
                (unless (eq? (gate-next-id gate 1000) 1)
                  (set! lost (+ lost 1))
                ) ;unless
                (let ((res (g_select-poll! (car op) gate 9999)))
                  (unless
                    (and (vector? res)
                      (if (eq? mode 'close)
                        (eof-object? (vector-ref res 2))
                        (equal? (vector-ref res 2) expected)
                      ) ;if
                    ) ;and
                    (set! bad-result (+ bad-result 1))
                  ) ;unless
                ) ;let
                (if (g_gate-try-wait gate) (set! bad-result (+ bad-result 1)))
              ) ;begin
              (unless (eq? (chan-recv! ack-ch 5000 #f) 'done)
                (set! bad-result (+ bad-result 1))
              ) ;unless
            ) ;if
          ) ;let
        ) ;let
        (loop (+ k 1))
      ) ;when
    ) ;let
    (chan-send! cmd-ch 'stop 5000)
    (unless (eq? (chan-recv! ack-ch 5000 #f) 'exit)
      (set! bad-result (+ bad-result 1))
    ) ;unless
    (list lost bad-result)
  ) ;let*
) ;define

(check (test-gate-binding 'close 0 300 0 12000 #t) => '(0 0))
(check (test-gate-binding 'send 1 600 100 5000 'payload) => '(0 0))

;; 9. watcher id 隔离与单次消费：同轮多分支就绪只唤醒一次，完成后无残留
;; 10. 竞争失败后重新挂起：旧 watcher 不再使用，只响应新绑定的 watcher id
(let* ((gate (g_make-gate))
       (ch (make-chan 1))
       (competing-ch (make-chan 1))
       (op (g_select-op (list ch competing-ch) '() -1 gate 201))
      ) ;
  (chan-try-send! ch 'first)
  (chan-try-send! competing-ch 'also-first)
  (check (gate-next-id gate 1000) => 201)
  (check (g_gate-try-wait gate) => #f)
  (check (chan-try-recv! ch 'empty) => 'first)
  (check (chan-try-recv! competing-ch 'empty) => 'also-first)
  (let ((op2 (g_select-poll! (car op) gate 202)))
    (check (pair? op2) => #t)
    (check (g_gate-try-wait gate) => #f)
    (chan-try-send! ch 'second)
    (chan-try-send! competing-ch 'second-other)
    (check (gate-next-id gate 1000) => 202)
    (check (g_gate-try-wait gate) => #f)
    (let* ((res (g_select-poll! (car op2) gate 203)) (val (result-recv-value res)))
      (check (if (or (eq? val 'second) (eq? val 'second-other)) #t #f) => #t)
      (check (if (eq? val 'second)
               (chan-try-recv! competing-ch 'empty)
               (chan-try-recv! ch 'empty)
             ) ;if
        =>
        (if (eq? val 'second) 'second-other 'second)
      ) ;check
      (check (chan-try-recv! ch 'empty) => 'empty)
      (check (chan-try-recv! competing-ch 'empty) => 'empty)
      (check (g_gate-try-wait gate) => #f)
    ) ;let*
  ) ;let
) ;let*

;; 11. 超时裁决：竞争失败后仍以原 deadline 超时，到期只唤醒本轮绑定的 id
;; 使用宽松的 1000ms deadline，避免 CI 高负载下重入 poll 前已超 deadline 导致测试抖动
(let* ((gate (g_make-gate)) (ch (make-chan 1)) (t0 (g_now-ms)))
  (let ((op (g_select-op (list ch) '() 1000 gate 301)))
    (check (pair? op) => #t)
    (chan-try-send! ch 'transient)
    (check (gate-next-id gate 2000) => 301)
    (check (chan-try-recv! ch 'empty) => 'transient)
    (let ((op2 (g_select-poll! (car op) gate 302)))
      (check (pair? op2) => #t)
      (check (gate-next-id gate 2000) => 302)
      (check (g_gate-try-wait gate) => #f)
      (check (g_select-poll! (car op2) gate 303) => #f)
      (check (>= (- (g_now-ms) t0) 900) => #t)
      (check (g_gate-try-wait gate) => #f)
    ) ;let
  ) ;let
) ;let*

(let* ((gate (g_make-gate)) (ch (make-chan 1)) (t0 (g_now-ms)))
  (let ((op (g_select-op (list ch) '() 1000 gate 401)))
    (check (pair? op) => #t)
    (check (chan-try-send! ch 'before-deadline) => #t)
    (check (gate-next-id gate 2000) => 401)
    (check (result-recv-value (g_select-poll! (car op) gate 402))
      =>
      'before-deadline
    ) ;check
    (let loop
      ()
      (when (< (- (g_now-ms) t0) 1100)
        (g_msleep 5)
        (loop)
      ) ;when
    ) ;let
    (check (g_gate-try-wait gate) => #f)
    (check (chan-try-send! ch 'late) => #t)
    (check (g_gate-try-wait gate) => #f)
    (check (chan-try-recv! ch 'empty) => 'late)
  ) ;let
) ;let*

(check-report)
