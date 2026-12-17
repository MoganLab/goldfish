;; process-info
;; 一次性采集进程信息聚合快照，返回 process-info 记录。
;;
;; 语法
;; ----
;; (process-info)
;; (process-info pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; process-info?
;; 聚合记录，字段通过 process-info-* 访问器读取：
;; pid 为进程号；name/exe/ppid/create-time/status/cpu-times/
;; memory-info/num-threads 语义与同名单项查询函数一致。
;;
;; 说明
;; ----
;; 逐字段采集，不保证各字段来自同一时刻；采集时进程恰好退出
;; 的字段回退 #f，进程整体不存在时仍报 process-not-found-error。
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

(define info (process-info))
(check-true (process-info? info))
(check (process-info-pid info) => (getpid))
(check (process-info-name info) => (process-name))
(check-true (string? (process-info-exe info)))
(check (process-info-ppid info) => (process-ppid))
(check-true (real? (process-info-create-time info)))
(check-true (and (memq (process-info-status info) '(running sleeping stopped
                                                     zombie idle))
              #t
            ) ;and
) ;check-true
(check-true (cpu-times? (process-info-cpu-times info)))
(check-true (memory-info? (process-info-memory-info info)))
(check-true (>= (process-info-num-threads info) 1))

;; 显式传入当前进程 pid 与省略等价
(check (process-info-pid (process-info (getpid))) => (getpid))

(for-each (lambda (pid) (check-catch 'type-error (process-info pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-info 0))
(check-catch 'value-error (process-info -1))
(check-catch 'process-not-found-error (process-info 999999))

(check-report)
