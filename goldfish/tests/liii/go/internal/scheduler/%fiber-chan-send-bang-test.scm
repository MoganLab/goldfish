;; %fiber-chan-send!
;; 有缓冲通道 fiber 版发送的 watcher 生命周期回归测试：
;; 验证挂起发送完成重试后，不再向调度器 gate 遗留失效唤醒事件。
;;
;; 语法
;; ----
;; (%fiber-chan-send! ch val)
;;
;; 参数
;; ----
;; ch : channel
;; 目标通道（本文件覆盖有缓冲通道的满缓冲挂起场景）。
;; val : any
;; 待发送的可序列化值。
;;
;; 返回值
;; ----
;; boolean
;; 发送成功返回 #t。
;;
;; 说明
;; ----
;; 测试通过 %set-scheduler-idle-return! 让调度器在 fiber 挂起后立即返回，
;; 并用 g_gate-try-wait 非阻塞排空本会话 gate 事件队列，因此所有断言
;; 都是确定性的，不依赖 sleep 或耗时阈值。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

(%set-scheduler-idle-return!)

;; 从 %fiber-chan-send! 闭包环境取出其私有的 *gate*，仅用于非阻塞排空与计数

(define test-gate (let-ref (funclet %fiber-chan-send!) '*gate*))

(define (drain-gate)
  (let loop
    ((n 0))
    (if (g_gate-try-wait test-gate) (loop (+ n 1)) n)
  ) ;let
) ;define

;; 1. 单个挂起发送者完成重试后，后续读写不再产生历史唤醒

(let ((ch (make-chan 1)) (done 0))
  (chan-send! ch 'seed)
  (spawn-fiber (lambda () (%fiber-chan-send! ch 'payload) (set! done (+ done 1))))
  (fiber-scheduler-run!)
  ;; 此时发送者因缓冲满已挂起，gate 中不应有残留事件
  (check done => 0)
  (check (drain-gate) => 0)
  ;; 腾出一个位置：C++ 唤醒发送者（产生恰好一次 gate 事件）并触发重试
  (check (chan-try-recv! ch 'missed) => 'seed)
  (fiber-scheduler-run!)
  (check done => 1)
  (check (chan-try-recv! ch 'missed) => 'payload)
  (drain-gate)
  ;; 后续每一轮「发送 + 接收」都不应再触发旧发送者的唤醒事件
  (let loop
    ((i 0) (stale 0))
    (if (= i 10)
      (check stale => 0)
      (begin
        (chan-try-send! ch i)
        (chan-try-recv! ch 'missed)
        (loop (+ i 1) (+ stale (drain-gate)))
      ) ;begin
    ) ;if
  ) ;let
) ;let

;; 2. 连续 100 次「缓冲满 → 挂起发送 → 接收 → 完成发送」后无历史 watcher 累积

(let ((ch (make-chan 1)) (done 0))
  (chan-send! ch 0)
  (let loop
    ((i 1))
    (when (<= i 100)
      (spawn-fiber (lambda () (%fiber-chan-send! ch i) (set! done (+ done 1))))
      (fiber-scheduler-run!)
      (chan-try-recv! ch 'missed)
      (fiber-scheduler-run!)
      (loop (+ i 1))
    ) ;when
  ) ;let
  (check done => 100)
  (drain-gate)
  (chan-try-recv! ch 'missed)
  (chan-try-send! ch 'probe)
  (chan-try-recv! ch 'missed)
  (check (drain-gate) => 0)
) ;let

;; 3. 竞争重试：腾出的缓冲位被第三方抢占时，原发送者重新挂起并最终恰好交付一次

(let ((ch (make-chan 1)) (done 0))
  (chan-send! ch 'first)
  (spawn-fiber (lambda () (%fiber-chan-send! ch '(list 1 #(2 3))) (set! done (+ done 1)))
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (drain-gate)
  ;; 释放缓冲位，触发发送者唤醒事件，但暂不调度它恢复
  (check (chan-try-recv! ch 'missed) => 'first)
  ;; 第三方抢先占据刚腾出的缓冲位
  (check (chan-try-send! ch 'thief) => #t)
  ;; 原发送者恢复后发现缓冲又满，应重新挂起而不是失败或丢弃载荷
  (fiber-scheduler-run!)
  (check done => 0)
  (drain-gate)
  ;; 取走第三方载荷，再次唤醒原发送者
  (check (chan-try-recv! ch 'missed) => 'thief)
  (fiber-scheduler-run!)
  (check done => 1)
  (check (chan-try-recv! ch 'missed) => '(list 1 #(2 3)))
  (drain-gate)
  (chan-try-send! ch 'after)
  (chan-try-recv! ch 'missed)
  (check (drain-gate) => 0)
) ;let

;; 4. 关闭时唤醒挂起的缓冲发送者，发送者收到 value-error，不遗留后续唤醒

(let ((ch (make-chan 1)) (caught #f) (done #f))
  (chan-send! ch 'occupied)
  (spawn-fiber
    (lambda ()
      (catch #t
        (lambda () (%fiber-chan-send! ch 'blocked) (set! done #t))
        (lambda (tag args) (set! caught tag))
      ) ;catch
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check caught => #f)
  (chan-close! ch)
  (fiber-scheduler-run!)
  (check caught => 'value-error)
  (check done => #f)
  (drain-gate)
  (check (drain-gate) => 0)
) ;let

;; 5. 无缓冲 rendezvous：载荷被取走后发送者确认完成，不遗留后续唤醒

(let ((ch (make-chan 0)) (done 0))
  (spawn-fiber (lambda () (%fiber-chan-send! ch (vector 'rv 7)) (set! done (+ done 1)))
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check done => 0)
  (check (chan-try-recv! ch 'missed) => #(rv 7))
  (fiber-scheduler-run!)
  (check done => 1)
  (drain-gate)
  ;; 后续空通道上的收发不应再唤醒已完成的 rendezvous 发送者
  (check (chan-try-recv! ch 'still-empty) => 'still-empty)
  (check (drain-gate) => 0)
) ;let

;; 6. 无缓冲挂起发送在通道关闭后被唤醒，收到 value-error，不遗留载荷与唤醒

(let ((ch (make-chan 0)) (caught #f))
  (spawn-fiber
    (lambda ()
      (catch #t
        (lambda () (%fiber-chan-send! ch '(unclaimed (1 2))) #f)
        (lambda (tag args) (set! caught tag))
      ) ;catch
    ) ;lambda
  ) ;spawn-fiber
  (fiber-scheduler-run!)
  (check caught => #f)
  (chan-close! ch)
  (fiber-scheduler-run!)
  (check caught => 'value-error)
  (drain-gate)
  (check (drain-gate) => 0)
) ;let

(check-report)
