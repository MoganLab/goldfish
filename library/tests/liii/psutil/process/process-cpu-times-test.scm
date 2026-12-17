;; process-cpu-times
;; 查询进程的 CPU 累计时间，返回 cpu-times 记录。
;;
;; 语法
;; ----
;; (process-cpu-times)
;; (process-cpu-times pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; cpu-times?
;; CPU 累计时间记录，user/system 分别为用户态与内核态时间（秒）；
;; children-user/children-system 为已回收子进程的累计时间，
;; macOS/Windows 不提供该数据，为 0。
;;
;; 错误处理
;; ----
;; type-error
;; pid 不是精确整数时抛出。
;;
;; value-error
;; pid 不是正整数时抛出。
;;
;; process-not-found-error
;; 进程不存在时抛出。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

(define times (process-cpu-times))
(check-true (cpu-times? times))
(check-true (real? (cpu-times-user times)))
(check-true (>= (cpu-times-user times) 0))
(check-true (>= (cpu-times-system times) 0))
(check-true (>= (cpu-times-children-user times) 0))
(check-true (>= (cpu-times-children-system times) 0))

;; 显式传入当前进程 pid 与省略等价
(check-true (cpu-times? (process-cpu-times (getpid))))

;; 累计时间单调不减
(let ((t0 (+ (cpu-times-user times) (cpu-times-system times)))
      (t1
        (let ((again (process-cpu-times)))
          (+ (cpu-times-user again) (cpu-times-system again))
        ) ;let
      ) ;t1
     ) ;
  (check-true (>= t1 t0))
) ;let

(for-each (lambda (pid) (check-catch 'type-error (process-cpu-times pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-cpu-times 0))
(check-catch 'value-error (process-cpu-times -1))
(check-catch 'process-not-found-error (process-cpu-times 999999))

(check-report)
