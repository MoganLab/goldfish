;; select
;; 协程级挂起 select 的回归测试：单 worker 下 select 间配对、重复与历史唤醒免疫、
;; 超时后的残留清理，以及超时与投递竞争下的恰好一次交付。
;;
;; 语法
;; ----
;; (select ((chan-recv! ch v) body ...) ((chan-send! ch val) body ...)
;;         (timeout ms body ...))
;;
;; 参数
;; ----
;; ch : channel
;; 参与 select 的通道（有缓冲或无缓冲）。
;;
;; ms : integer?
;; 超时毫秒数。
;;
;; 返回值
;; ----
;; any
;; 命中分支的执行结果；超时未命中时返回 timeout 分支的结果。
;;
;; 说明
;; ----
;; 覆盖带 timeout 与无 timeout 的 select 在 worker 会话中的协程挂起路径。
;; 本测试可直接以 GOLDFISH_GO_WORKERS=1 运行，验证不依赖额外线程扩容。

(import (liii check) (liii go) (scheme time))

(check-set-mode! 'report-failed)

(define (remove-duplicates-local lst)
  (let loop
    ((xs lst) (acc '()))
    (cond ((null? xs) acc)
          ((member (car xs) acc) (loop (cdr xs) acc))
          (else (loop (cdr xs) (cons (car xs) acc)))
    ) ;cond
  ) ;let
) ;define

(define (sort-list-int lst)
  (if (null? lst)
    '()
    (let insert
      ((x (car lst)) (rest (sort-list-int (cdr lst))))
      (cond ((null? rest) (list x))
            ((<= x (car rest)) (cons x rest))
            (else (cons (car rest) (insert x (cdr rest))))
      ) ;cond
    ) ;let
  ) ;if
) ;define

(define (make-seq n)
  (let build
    ((i n) (acc '()))
    (if (< i 1) acc (build (- i 1) (cons i acc)))
  ) ;let
) ;define

;; 1. 单 worker 友好：两个 worker 任务在无缓冲通道上以带 timeout 的 select 互相配对。
;;    若 select 阻塞物理线程且只有 1 个 worker，双方都会超时。

(define (st-sel-send ch out val)
  (let ((res (select ((chan-send! ch val) 'sent) (timeout 5000 'send-timeout))))
    (chan-send! out (list res) 5000)
  ) ;let
) ;define

(define (st-sel-recv ch out)
  (let ((res (select ((chan-recv! ch v) v) (timeout 5000 'recv-timeout))))
    (chan-send! out (list res) 5000)
  ) ;let
) ;define

(let loop
  ((trial 0) (bad 0))
  (when (< trial 10)
    (let ((ch (make-chan 0)) (out-a (make-chan 1)) (out-b (make-chan 1)))
      (go (st-sel-recv ch out-a))
      (go (st-sel-send ch out-b (list 'payload trial)))
      (let ((a (chan-recv! out-a 10000 'timeout)) (b (chan-recv! out-b 10000 'timeout)))
        (loop (+ trial 1)
          (+ bad
            (if
              (and (equal? a (list (list 'payload trial))) (equal? b '(sent)))
              0
              1
            ) ;if
          ) ;+
        ) ;loop
      ) ;let
    ) ;let
  ) ;when
  (if (= trial 10) (check bad => 0))
) ;let

;; 2. 单 worker 上多个 select 协程挂起后，由最后一个到达的任务依次唤醒全部完成，
;;    验证挂起的是协程而非物理线程（有限 timeout 分支同样不能阻塞调度）。

(define (st-recv-then-forward ch out tag)
  (let ((v (select ((chan-recv! ch x) (list tag x)) (timeout 5000 (list tag 'timeout))))
       ) ;
    (chan-send! out v 5000)
  ) ;let
) ;define

(let ((ch (make-chan 0)) (out (make-chan 8)))
  (let loop
    ((i 0))
    (when (< i 6)
      (go (st-recv-then-forward ch out i))
      (loop (+ i 1))
    ) ;when
  ) ;let
  ;; 6 个接收者全部挂起后，再投递 6 个不同值（由独立任务发送）
  (define (st-burst-sender ch vals)
    (let loop
      ((vs vals))
      (when (pair? vs)
        (chan-send! ch (car vs) 5000)
        (loop (cdr vs))
      ) ;when
    ) ;let
  ) ;define
  (go (st-burst-sender ch '(10 20 30 40 50 60)))
  (let collect
    ((acc '()) (n 0))
    (if (= n 6)
      (let ((vals (map cadr acc)))
        (check (length (remove-duplicates-local vals)) => 6)
        (check (apply + vals) => 210)
      ) ;let
      (let ((r (chan-recv! out 5000 'timeout)))
        (check (and (pair? r) (eq? (car r) 'timeout)) => #f)
        (collect (cons r acc) (+ n 1))
      ) ;let
    ) ;if
  ) ;let
) ;let

;; 3. 重复唤醒免疫：已完成 select 的通道后续收发，不得唤醒已退出的协程或消费新消息。

(let ((ch (make-chan 2)) (extra (make-chan 1)) (counter 0) (done (make-chan 1)))
  (define (st-once-then-spin ch extra counter-ch)
    (select ((chan-recv! ch v) (chan-send! counter-ch v 5000))
            (timeout 3000 'never)
    ) ;select
    ;; select 已完成；之后若被残留 gate 事件错误唤醒也不应再次执行收发
    (chan-send! counter-ch 'finished 5000)
  ) ;define
  (go (st-once-then-spin ch extra done))
  (g_msleep 30)
  (chan-send! ch 'first 1000)
  (check (chan-recv! done 3000) => 'first)
  (check (chan-recv! done 3000) => 'finished)
  ;; 后续向 ch 发送数据只能留在缓冲中，不会被已完成的 select 偷偷消费
  (chan-send! ch 'second)
  (chan-send! ch 'third)
  (g_msleep 30)
  (check (chan-try-recv! ch 'miss) => 'second)
  (check (chan-try-recv! ch 'miss) => 'third)
  (check (chan-try-recv! ch 'miss) => 'miss)
) ;let

;; 4. 超时清理：select 超时返回后，晚到的消息仍完整保留给后续普通接收，
;;    且同一通道可立即再次 select 并正常命中。

(let ((ch (make-chan 2)))
  (check (select ((chan-recv! ch v) v) (timeout 40 'expired)) => 'expired)
  (check (chan-send! ch 'late-1 1000) => #t)
  (check (chan-send! ch 'late-2 1000) => #t)
  ;; 再次 select 应立即读到 late-1，且晚到的 late-2 不被丢弃
  (check (select ((chan-recv! ch v) v) (timeout 500 'wrong)) => 'late-1)
  (check (chan-recv! ch 1000 'timeout) => 'late-2)
  ;; 连续多次超时后再发送复合载荷，依然恰好交付一次
  (let loop
    ((i 0))
    (when (< i 20)
      (check (select ((chan-recv! ch v) v) (timeout 5 't)) => 't)
      (loop (+ i 1))
    ) ;when
  ) ;let
  (chan-send! ch '(deep (1 2) #(3 4)))
  (check (select ((chan-recv! ch v) v)
                 (timeout 500 'wrong)
         ) ;select
    =>
    '(deep (1 2) #(3 4))
  ) ;check
  (check (chan-try-recv! ch 'empty) => 'empty)
) ;let

;; 5. 超时与投递竞争下恰好一次交付：多个接收 select 同时挂起，发送 N 个不同值，
;;    统计所有成功发送的值与所有接收到的值完全一致（无丢失、无重复、无幽灵）。

(define (st-race-receiver ch out id)
  (let ((v (select ((chan-recv! ch x) x) (timeout 120 'timeout))))
    (chan-send! out (list id v) 5000)
  ) ;let
) ;define

(define (st-race-sender ch n)
  (let loop
    ((k 1))
    (when (<= k n)
      (chan-send! ch k 3000)
      (loop (+ k 1))
    ) ;when
  ) ;let
) ;define

(let loop
  ((trial 0) (bad 0))
  (if (= trial 8)
    (check bad => 0)
    (let* ((ch (make-chan 0)) (out (make-chan 16)) (n 6))
      ;; 12 个接收者竞争 6 个发送值
      (let spawn
        ((i 0))
        (when (< i 12)
          (go (st-race-receiver ch out i))
          (spawn (+ i 1))
        ) ;when
      ) ;let
      (go (st-race-sender ch n))
      (let collect
        ((got '()) (m 0))
        (if (= m 12)
          (let* ((vals (map cadr got))
                 (received
                   (let flt
                     ((vs vals) (acc '()))
                     (cond ((null? vs) acc)
                           ((eq? (car vs) 'timeout) (flt (cdr vs) acc))
                           (else (flt (cdr vs) (cons (car vs) acc)))
                     ) ;cond
                   ) ;let
                 ) ;received
                 (sorted (sort-list-int received))
                ) ;
            ;; 恰好收到 1..N 各一次（值互不重复），其余为 timeout
            (let ((ok (equal? sorted (make-seq n))))
              (loop (+ trial 1) (+ bad (if ok 0 1)))
            ) ;let
          ) ;let*
          (collect (cons (chan-recv! out 5000 'timeout) got) (+ m 1))
        ) ;if
      ) ;let
    ) ;let*
  ) ;if
) ;let

;; 6. timeout => proc 与 ((timeout ms) => proc) 在 fiber 路径下传递合理的耗时毫秒数

(let ((ch (make-chan 1)) (done (make-chan 1)))
  (define (st-timeout-arrow ch done)
    (select
     ((chan-recv! ch v) (chan-send! done (list 'unexpected v)))
     ((timeout 50) => (lambda (ms) (chan-send! done (list 'arrow ms))))
    ) ;select
  ) ;define
  (go (st-timeout-arrow ch done))
  (let ((r (chan-recv! done 3000 'timeout)))
    (check (and (pair? r) (eq? (car r) 'arrow)) => #t)
    (check (>= (cadr r) 40) => #t)
  ) ;let
) ;let

(check-report)
