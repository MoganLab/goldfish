;; chan-recv! / chan-send! (带 timeout)
;; worker 会话下同会话 fiber 间带 timeout 的 rendezvous 回归测试。
;;
;; v18.11.91 由 #1436 引入：worker 会话下带 timeout 的 chan-recv!/chan-send!
;; 一律回退阻塞 C 原语，物理阻塞当前 worker 线程。当两个同会话 fiber 通过
;; 无缓冲通道互相交接（一个 send、一个 recv）时，先运行的 fiber 阻塞会
;; 卡住 worker 线程，使另一个就绪 fiber 永远无法运行，rendezvous 失败、
;; 双方超时。修复后：存在同会话就绪 fiber 时仍走协程级挂起，调度器切换
;; 运行另一个 fiber，双方配对交付。
;;
;; 语法
;; ----
;; (chan-recv! ch timeout-ms [default])
;; (chan-send! ch val timeout-ms)
;;
;; 参数
;; ----
;; ch : channel  timeout-ms : integer?  default : any  val : any
;;
;; 返回值
;; ----
;; any
;; chan-recv! 返回接收值、超时的 default 或关闭时的 eof-object；
;; chan-send! 返回 #t（成功）或 #f（超时），向已关闭通道发送抛 value-error。
;;
;; 说明
;; ----
;; 本测试使用 %set-scheduler-idle-return! + spawn-fiber 在单个 worker
;; 调度器内确定性复现同会话 fiber 间的带 timeout rendezvous。

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

;; 启用 worker 会话语义：调度器空闲即返回 C++ 层，不 park 线程。
(%set-scheduler-idle-return!)

;; 1. 两个 fiber 通过无缓冲通道带 timeout rendezvous：send 先入队，recv
;;    后入队。修复前 send 阻塞物理线程，recv 永不运行，双方超时；
;;    修复后 send 挂起协程，调度器运行 recv，配对成功。
(let ((ch (make-chan 0)) (send-res 'unset) (recv-res 'unset))
  (spawn-fiber (lambda () (set! send-res (chan-send! ch 'x 1000))))
  (spawn-fiber (lambda () (set! recv-res (chan-recv! ch 1000 'to))))
  (fiber-scheduler-run!)
  (check send-res => #t)
  (check recv-res => 'x)
) ;let

;; 2. 顺序无关：recv 先入队，send 后入队。
(let ((ch (make-chan 0)) (send-res 'unset) (recv-res 'unset))
  (spawn-fiber (lambda () (set! recv-res (chan-recv! ch 1000 'to))))
  (spawn-fiber (lambda () (set! send-res (chan-send! ch 'y 1000))))
  (fiber-scheduler-run!)
  (check recv-res => 'y)
  (check send-res => #t)
) ;let

;; 3. 带默认值的 recv 与 send rendezvous。
(let ((ch (make-chan 0)) (send-res 'unset) (recv-res 'unset))
  (spawn-fiber (lambda () (set! send-res (chan-send! ch 'z 1000))))
  (spawn-fiber (lambda () (set! recv-res (chan-recv! ch 1000 'default))))
  (fiber-scheduler-run!)
  (check send-res => #t)
  (check recv-res => 'z)
) ;let

;; 4. 修复不应破坏单 fiber 阻塞语义：无其它就绪 fiber 时 worker 会话仍
;;    回退阻塞，超时返回 default（与 chan-timeout-worker-fallback-test 一致）。
(let ((ch (make-chan 0)) (got 'unset) (t0 (g_now-ms)) (elapsed 0))
  (spawn-fiber
    (lambda ()
      (set! got (chan-recv! ch 60 'to))
      (set! elapsed (- (g_now-ms) t0))))
  (fiber-scheduler-run!)
  (check got => 'to)
  (check (>= elapsed 50) => #t)
) ;let

(check-report)
