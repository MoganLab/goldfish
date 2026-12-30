;; select
;; 协程级 select 在「arm 重试预算耗尽」回退路径上的 deadline 强制回归测试。
;;
;; 语法
;; ----
;; (g_select-op recv-chs send-pairs timeout-ms gate id)
;; (g_select-poll! op gate id)
;; (g_select-arm-retry-budget! n)
;;
;; 参数
;; ----
;; recv-chs : list
;; 接收分支的通道列表。
;; send-pairs : list
;; 发送分支的 (channel . value) 对列表。
;; timeout-ms : integer
;; 超时毫秒数，-1 表示无限等待，0 表示非阻塞。
;; gate : go-gate
;; fiber 跨线程唤醒门闩。
;; id : integer
;; 本轮挂起使用的 watcher id。
;; n : integer
;; 内联重试预算（内部测试钩子）。
;;
;; 返回值
;; ----
;; vector | #f | list
;; g_select-op / g_select-poll! 命中返回 #(0 idx val) / #(1 idx)，超时返回 #f，
;; 需继续挂起返回 (op)；g_select-arm-retry-budget! 返回修改前的预算值。
;;
;; 说明
;; ----
;; g_select-op / g_select-poll! 在 step 探测与 arm_wakeup 绑定 gate 之间若持续
;; 到达未消费通知，内联重试预算会被耗尽并走回退路径：向 gate 投入当前 id 的重试
;; 事件后直接返回 (op) 句柄。回退路径没有绑定 gate，因此必须自行复核原 deadline
;; 并补挂超时定时器；否则等待对象保持 Pending，若后续 poll 被推迟到 deadline
;; 之后，迟到的投递仍会被接受并返回，超时语义被破坏。
;;
;; g_select-arm-retry-budget! 是内部测试钩子：把内联重试预算设为 0 可确定性地
;; 走到回退路径（生产路径使用默认预算 64，从不修改）。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

(define default-arm-budget 64)

;; 1. 预算耗尽回退：poll 被推迟到 deadline 之后时，迟到的缓冲投递不得被接受
(let* ((gate (g_make-gate))
       (ch (g_make-chan 1))
       (prev (g_select-arm-retry-budget! 0))
      ) ;
  (check prev => default-arm-budget)
  (let ((op (g_select-op (list ch) '() 200 gate 1)))
    (check (pair? op) => #t)
    ;; 恢复默认预算，让后续 poll 走完整推进循环（探测 + 登记 + 绑定）
    (g_select-arm-retry-budget! default-arm-budget)
    ;; 故意把 poll 推迟到 deadline 之后，模拟回退路径下唤醒被其他 fiber 延后
    (g_msleep 500)
    ;; 截止时间之后的迟到投递：缓冲通道照单全收
    (check (g_chan-send! ch 'late 0) => #t)
    ;; 修复后：deadline 到期时定时器已取消等待对象，poll 必须返回 #f 而非迟到载荷
    (check (g_select-poll! (car op) gate 2) => #f)
    ;; 迟到载荷未被 select 消费，仍留在缓冲中
    (check (g_chan-try-recv! ch 'empty) => 'late)
    ;; 回退路径主动投入过一次重试事件；超时取消未绑定 gate，不再产生残留事件
    (check (g_gate-try-wait gate) => 1)
    (check (g_gate-try-wait gate) => #f)
  ) ;let
) ;let*

;; 2. 预算耗尽回退：回退时 deadline 已过，必须直接裁决为超时而不是返回待挂起句柄
(let* ((gate (g_make-gate)) (ch (g_make-chan 1)))
  (g_select-arm-retry-budget! 0)
  (let ((op (g_select-op (list ch) '() 200 gate 11)))
    (check (pair? op) => #t)
    (g_select-arm-retry-budget! default-arm-budget)
    (g_msleep 500)
    ;; 预算再次耗尽回退：此时已过 deadline，必须返回 #f 而非新的 (op) 句柄
    (g_select-arm-retry-budget! 0)
    (check (g_select-poll! (car op) gate 12) => #f)
    (g_select-arm-retry-budget! default-arm-budget)
    (check (g_chan-send! ch 'late 0) => #t)
    (check (g_chan-try-recv! ch 'empty) => 'late)
  ) ;let
) ;let*

;; 3. 默认预算下常规路径不受影响：deadline 内投递命中，超时后不再接受迟到投递
(let* ((gate (g_make-gate)) (ch (g_make-chan 1)))
  (let ((op (g_select-op (list ch) '() 1000 gate 21)))
    (check (pair? op) => #t)
    (check (g_chan-send! ch 'in-time 0) => #t)
    (let ((res (g_select-poll! (car op) gate 22)))
      (check (and (vector? res)
               (= (vector-ref res 0) 0)
               (equal? (vector-ref res 2) 'in-time)
             ) ;and
        =>
        #t
      ) ;check
    ) ;let
  ) ;let
) ;let*

(check-report)
