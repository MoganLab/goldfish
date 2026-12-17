;; cpu-percent
;; 查询系统级 CPU 占用百分比。
;;
;; 语法
;; ----
;; (cpu-percent)
;; (cpu-percent interval)
;;
;; 参数
;; ----
;; interval : (or real? #f) 可选，缺省 #f
;; 非负实数；为 #f/0 时非阻塞（基于上次采样的瞬时值）；
;; 为正数时先 sleep interval 秒再采样，返回该时段的占用率。
;;
;; 返回值
;; ----
;; inexact-real?
;; 0.0–100.0 之间（多核可超 100，本实现为全局占用率故上限 100）。
;; 首次调用返回 0.0（无历史采样点，与 Python psutil.cpu_percent() 一致）。
;;
;; 错误处理
;; ----
;; type-error
;; interval 不是非负实数或 #f 时抛出。

(import (liii check) (liii psutil) (liii time))

(check-set-mode! 'report-failed)

;; 首次调用返回 0.0（无历史采样点）
(check (cpu-percent) => 0.0)

;; 非阻塞调用应返回 0–100 之间的实数
(let ((p (cpu-percent)))
  (check-true (real? p))
  (check-true (inexact? p))
  (check-true (and (>= p 0.0) (<= p 100.0)))
) ;let

;; 阻塞调用（小 interval）应返回 0–100 之间的实数
(let ((p (cpu-percent 0.1)))
  (check-true (real? p))
  (check-true (and (>= p 0.0) (<= p 100.0)))
) ;let

;; 多次非阻塞调用结果均合法
(check-true
  (let loop
    ((i 0) (ok #t))
    (if (>= i 5)
      ok
      (let ((p (cpu-percent)))
        (loop (+ i 1) (and ok (<= 0.0 p 100.0)))
      ) ;let
    ) ;if
  ) ;loop
) ;check-true

;; 非法 interval 报 type-error
(check-catch 'type-error (cpu-percent -1))
(check-catch 'type-error (cpu-percent "0.1"))

(check-report)
