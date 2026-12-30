;; fiber-scheduler-run!
;; 启动协程调度器，运行直到所有就绪 fiber 执行完毕。
;;
;; 语法
;; ----
;; (fiber-scheduler-run!)
;;
;; 参数
;; ----
;; 无
;;
;; 返回值
;; ----
;; #t

(import (liii check) (liii go) (liii go internal scheduler))

(check-set-mode! 'report-failed)

;; 大规模协程压测：1 万个协程

(define N 10000)

(define count-val 0)
(let loop
  ((i 0))
  (if (< i N)
    (begin
      (spawn-fiber (lambda () (set! count-val (+ count-val 1))))
      (loop (+ i 1))
    ) ;begin
  ) ;if
) ;let
(fiber-scheduler-run!)
(check count-val => N)

(check-report)
