;; process-children
;; 查询进程的直接子进程 pid 列表。
;;
;; 语法
;; ----
;; (process-children)
;; (process-children pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; list?
;; 直接子进程的 pid 列表（正精确整数，不含孙进程），
;; 无子进程时返回空表。
;;
;; 说明
;; ----
;; Windows/macOS 按全量进程枚举过滤父 pid，返回的是快照；
;; 父进程退出后 pid 被复用时，历史孤儿的 ppid 可能仍指向该 pid。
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

(import (liii check)
  (liii os)
  (liii psutil)
  (liii subprocess)
  (scheme process-context)
) ;import

(check-set-mode! 'report-failed)

;; 当前进程的子进程列表：元素均为正精确整数

(define (valid-pid-list? pids)
  (and (list? pids)
    (let loop
      ((rest pids))
      (or (null? rest) (and (integer? (car rest)) (> (car rest) 0) (loop (cdr rest))))
    ) ;let
  ) ;and
) ;define

(check-true (valid-pid-list? (process-children)))

;; spawn 一个睡眠子进程，验证其出现在列表中且 ppid 指回当前进程；
;; 结束后 kill + wait + close，确保不留孤儿进程。
(let* ((gf (car (command-line)))
       (child (process-spawn (list gf "eval" "(import (liii time)) (sleep 30)")))
       (cpid (process-pid child))
      ) ;
  (check-true (and (memq cpid (process-children)) #t))
  (check-true
    (and (memq cpid (process-children (getpid))) #t)
  ) ;check-true
  (check (process-ppid cpid) => (getpid))
  ;; 子进程自己的子进程列表：元素合法且不含自身
  ;; （Windows 上 gf 会再派生 conhost.exe，故不要求为空）
  (let ((grand (process-children cpid)))
    (check-true (valid-pid-list? grand))
    (check-false (and (memq cpid grand) #t))
  ) ;let
  (process-kill child)
  (process-wait child 5000)
  (process-close child)
  (check-false (and (memq cpid (process-children)) #t))
) ;let*

(for-each (lambda (pid) (check-catch 'type-error (process-children pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-children 0))
(check-catch 'value-error (process-children -1))
(check-catch 'process-not-found-error (process-children 999999))

(check-report)
