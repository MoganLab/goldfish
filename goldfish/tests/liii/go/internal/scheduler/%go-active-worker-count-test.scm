;; %go-active-worker-count
;; 返回当前已创建的 worker 线程数量（库内部接口，不从 (liii go) 公开导出）。
;;
;; 语法
;; ----
;; (%go-active-worker-count)
;;
;; 参数
;; ----
;; 无
;;
;; 返回值
;; ----
;; integer
;; 当前已创建的 worker 线程数；线程池尚未创建时为 0。
;;
;; 说明
;; ----
;; 线程池按需创建：只有派发后台任务后才会真正创建 worker 会话，
;; 因此该值通常小于等于 go-worker-count 返回的配置上限。

(import (liii check)
  (liii go)
  (only (liii go internal scheduler) %go-active-worker-count)
) ;import

(check-set-mode! 'report-failed)

(check (integer? (%go-active-worker-count)) => #t)
(check (<= 0 (%go-active-worker-count) (go-worker-count)) => #t)

(define out-ch (make-chan 1))

(define (report-count ch)
  (chan-send! ch 'done)
) ;define
(go (report-count out-ch))
(check (chan-recv! out-ch 3000 'timeout) => 'done)
(check (>= (%go-active-worker-count) 1) => #t)
(check (<= (%go-active-worker-count) (go-worker-count)) => #t)

(check-report)
