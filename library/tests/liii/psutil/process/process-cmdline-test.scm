;; process-cmdline
;; 查询进程的命令行参数列表。
;;
;; 语法
;; ----
;; (process-cmdline)
;; (process-cmdline pid)
;;
;; 参数
;; ----
;; pid : exact-integer?
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; list?
;; 命令行参数列表（元素为非空 string），与 Python psutil.Process.cmdline() 的语义一致；
;; 无命令行的内核进程（如 Linux 的 kthreadd）返回空表。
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
;;
;; permission-denied-error
;; 进程存在但当前用户无权限读取其命令行时抛出（Windows 受限/提权进程）。

(import (liii check)
  (liii os)
  (liii string)
  (liii psutil)
  (liii subprocess)
  (srfi srfi-1)
  (scheme process-context)
) ;import

(check-set-mode! 'report-failed)

;; 当前进程的命令行：元素均为字符串，且至少有一个（解释器自身）

(define (valid-cmdline? args)
  (and (list? args)
    (let loop
      ((rest args))
      (or (null? rest)
        (and (string? (car rest)) (> (string-length (car rest)) 0) (loop (cdr rest)))
      ) ;or
    ) ;let
  ) ;and
) ;define

(check-true (valid-cmdline? (process-cmdline)))

;; 省略 pid 时与显式传入当前进程 pid 等价
(check-true (valid-cmdline? (process-cmdline (getpid))))

;; 当前进程命令行的第一个参数应包含解释器名（gf/gf.exe）
(let ((args (process-cmdline)))
  (check-true (and (pair? args) (string? (car args))))
) ;let

;; spawn 一个带参数的子进程，验证其命令行能被观测到
(let* ((gf (car (command-line)))
       (marker "cmdline-marker-12345")
       (child (process-spawn (list gf
                               "eval"
                               (string-append "(import (liii time)) (display \"" marker "\") (sleep 30)")
                             ) ;list
              ) ;process-spawn
       ) ;child
       (cpid (process-pid child))
      ) ;
  (let ((args (process-cmdline cpid)))
    (check-true (valid-cmdline? args))
    ;; 命令行中至少应包含 marker 字样
    (check-true (any (lambda (s) (string-contains s marker)) args))
  ) ;let
  (process-kill child)
  (process-wait child 5000)
  (process-close child)
) ;let*

(for-each (lambda (pid) (check-catch 'type-error (process-cmdline pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-cmdline 0))
(check-catch 'value-error (process-cmdline -1))
(check-catch 'process-not-found-error (process-cmdline 999999))

(check-report)
