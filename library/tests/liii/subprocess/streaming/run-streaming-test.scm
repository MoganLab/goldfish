;; run-streaming
;; 以流式回调方式执行命令并逐行处理子进程输出。
;; 超时强杀时返回 #f；回调抛异常时终止子进程并关闭管道，异常继续向外传播。
;;
;; 语法
;; ----
;; (run-streaming command)
;; (run-streaming command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;; 待执行的命令。
;;
;; keyword value ... : 可选
;; :on-stdout — 标准输出每行回调过程 (lambda (line) ...)。
;; :on-stderr — 标准错误每行回调过程 (lambda (line) ...)。
;; :cwd — 工作目录。
;; :env — 环境变量键值对列表。
;; :timeout — 超时时间（秒）。
;; :idle-timeout — 空闲超时时间（秒，无输出超过设定时间强杀）。
;; :on-idle — 空闲预警回调过程 (lambda (proc idle-secs) ...)。
;;
;; 返回值
;; ----
;; integer
;; 子进程退出码，0 表示正常退出。

(import (scheme base)
  (scheme file)
  (liii base)
  (liii check)
  (liii os)
  (liii string)
  (liii subprocess)
  (liii subprocess run)
  (liii tempfile)
) ;import

(check-set-mode! 'report-failed)

;; 孤儿进程回归（#1814）辅助：子进程先写入自身 pid 再执行 tail；
;; 宿主在接口返回后按 pid 检查子进程是否已被终止。

(define (%pid-child-code pid-path tail)
  (string-append "import os, sys\n"
    "open(sys.argv[1], 'w').write(str(os.getpid()))\n"
    tail
  ) ;string-append
) ;define

(define (%read-pid path)
  (and (file-exists? path)
    (let ((port (open-input-file path)))
      (dynamic-wind (lambda () #f)
        (lambda ()
          (let ((line (read-line port)))
            (and (string? line) (string->number (string-trim line)))
          ) ;let
        ) ;lambda
        (lambda () (close-port port))
      ) ;dynamic-wind
    ) ;let
  ) ;and
) ;define

(define (%pid-alive? pid)
  (and pid
    (let-values (((out err code)
                  (if (os-windows?)
                    (%run-values (list "tasklist" "/FI" (string-append "PID eq " (number->string pid)) "/NH")
                      :stdout 'capture
                    ) ;%run-values
                    (%run-values (list "ps" "-p" (number->string pid) "-o" "pid=") :stdout 'capture)
                  ) ;if
                 ) ;
                ) ;
      (if (and (string? out) (string-contains? out (number->string pid))) #t #f)
    ) ;let-values
  ) ;and
) ;define

;; 执行 thunk 并断言：pid 已落盘且子进程已被终止（不遗留孤儿）。
;; 清理分支兜底 kill，避免断言失败时测试自身泄漏进程。

(define (%check-no-orphan tail thunk)
  (let-values (((port path) (make-temp-file "gf-streaming-" ".pid")))
    (close-output-port port)
    (dynamic-wind (lambda () #f)
      (lambda ()
        (let* ((cmd (list "python3" "-c" (%pid-child-code path tail) path))
               (ret (thunk cmd))
               (pid (%read-pid path))
              ) ;
          (check (integer? pid) => #t)
          (check (%pid-alive? pid) => #f)
          ret
        ) ;let*
      ) ;lambda
      (lambda ()
        (catch #t
          (lambda ()
            (let ((pid (%read-pid path)))
              (when (%pid-alive? pid)
                (process-kill-tree pid)
              ) ;when
            ) ;let
            (delete-file path)
          ) ;lambda
          (lambda args #f)
        ) ;catch
      ) ;lambda
    ) ;dynamic-wind
  ) ;let-values
) ;define

(let* ((lines '())
       (child-code (string-append "import sys\n" "print('alpha', flush=True)\n"
                     "print('beta', flush=True)\n"
                     "print('gamma', flush=True)\n"
                   ) ;string-append
       ) ;child-code
       (exit-code
         (run-streaming `("python3" "-c" ,child-code)
           :on-stdout (lambda (line) (set! lines (cons line lines)))
         ) ;run-streaming
       ) ;exit-code
      ) ;
  (check exit-code => 0)
  (check (reverse lines) => '("alpha" "beta" "gamma"))
) ;let*

;; 超时强杀并返回 #f
(let ((ret (run-streaming '("python3" "-c" "import time; time.sleep(5)")
             :on-stdout (lambda (line) #f)
             :timeout   0.2
           ) ;run-streaming
      ) ;ret
     ) ;
  (check ret => #f)
) ;let

;; 双流 (stdout + stderr) 流式处理
(let* ((stdout-lines '())
       (stderr-lines '())
       (child-code (string-append "import sys\n" "print('out-1', flush=True)\n"
                     "sys.stderr.write('err-1\\n')\n" "sys.stderr.flush()\n"
                     "print('out-2', flush=True)\n"
                     "sys.stderr.write('err-2\\n')\n" "sys.stderr.flush()\n"
                   ) ;string-append
       ) ;child-code
       (code
         (run-streaming `("python3" "-c" ,child-code)
           :on-stdout (lambda (l) (set! stdout-lines (cons l stdout-lines)))
           :on-stderr (lambda (l) (set! stderr-lines (cons l stderr-lines)))
         ) ;run-streaming
       ) ;code
      ) ;
  (check code => 0)
  (check (reverse stdout-lines) => '("out-1" "out-2"))
  (check (reverse stderr-lines) => '("err-1" "err-2"))
) ;let*

;; 周期性产生输出的长任务不被空闲超时误杀
(let* ((lines '())
       (child-code (string-append "import sys, time\n" "for i in range(3):\n"
                     "    time.sleep(0.2)\n"
                     "    print(f'beat-{i}', flush=True)\n"
                   ) ;string-append
       ) ;child-code
       (ret
         (run-streaming `("python3" "-c" ,child-code)
           :on-stdout    (lambda (l) (set! lines (cons l lines)))
           :timeout      10
           :idle-timeout 0.6
         ) ;run-streaming
       ) ;ret
      ) ;
  (check ret => 0)
  (check (reverse lines) => '("beat-0" "beat-1" "beat-2"))
) ;let*

;; 静默挂起任务触发空闲超时强杀并返回 #f
(let ((ret (run-streaming '("python3" "-c" "import time; time.sleep(10)")
             :on-stdout    (lambda (l) #f)
             :timeout      30
             :idle-timeout 0.3
           ) ;run-streaming
      ) ;ret
     ) ;
  (check ret => #f)
) ;let

;; 空闲预警回调 :on-idle 触发测试
(let* ((idle-calls '())
       (child-code (string-append "import sys, time\n"
                     "time.sleep(0.2)\n"
                     "print('ready', flush=True)\n"
                   ) ;string-append
       ) ;child-code
       (ret
         (run-streaming `("python3" "-c" ,child-code)
           :on-idle
           (lambda (proc idle-secs) (set! idle-calls (cons idle-secs idle-calls)))
           :idle-timeout 2.0
         ) ;run-streaming
       ) ;ret
      ) ;
  (check ret => 0)
  (check (> (length idle-calls) 0) => #t)
  (check (>= (car idle-calls) 0) => #t)
  (check (> (apply max idle-calls) 0) => #t)
) ;let*

;; 错误参数检查
(check-catch 'type-error
  (run-streaming '("python3" "-c" "pass") :on-stdout "not-a-proc")
) ;check-catch
(check-catch 'type-error
  (run-streaming '("python3" "-c" "pass") :on-stderr "not-a-proc")
) ;check-catch
(check-catch 'type-error
  (run-streaming '("python3" "-c" "pass") :on-idle "not-a-proc")
) ;check-catch
(check-catch 'type-error
  (run-streaming '("python3" "-c" "pass") :timeout "not-a-num")
) ;check-catch
(check-catch 'type-error
  (run-streaming '("python3" "-c" "pass") :idle-timeout "not-a-num")
) ;check-catch
(check-catch 'value-error (run-streaming '("python3" "-c" "pass") :timeout -1))
(check-catch 'value-error
  (run-streaming '("python3" "-c" "pass") :idle-timeout -1)
) ;check-catch
(check-catch 'value-error
  (run-streaming '("python3" "-c" "pass") :idle-timeout 0)
) ;check-catch
(check-catch 'value-error
  (run-streaming '("python3" "-c" "pass") :timeout 1 :idle-timeout 2)
) ;check-catch

;; 回归（#1814）：无回调 + :timeout 超时必须强杀进程树，不得遗留孤儿进程
(check (%check-no-orphan "import time; time.sleep(30)\n"
         (lambda (cmd) (run-streaming cmd :timeout 1))
       ) ;%check-no-orphan
  =>
  #f
) ;check

;; 回归（#1814）：on-stdout 抛异常时 dynamic-wind 清理强杀子进程并关闭管道，
;; 异常继续向外传播（子进程先写 pid 再输出，回调触发时 pid 必已落盘）
(check
  (%check-no-orphan "print('hello', flush=True)\nimport time; time.sleep(30)\n"
    (lambda (cmd)
      (catch #t
        (lambda ()
          (run-streaming cmd
            :on-stdout (lambda (l) (error 'boom "callback failure"))
            :timeout   30
          ) ;run-streaming
        ) ;lambda
        (lambda (tag . args) tag)
      ) ;catch
    ) ;lambda
  ) ;%check-no-orphan
  =>
  'boom
) ;check

;; 回归（#1814）：on-idle 抛异常同样强杀（延迟到 idle-secs > 0.5 再抛，
;; 确保子进程已完成启动并写入 pid）
(check
  (%check-no-orphan "import time; time.sleep(30)\n"
    (lambda (cmd)
      (catch #t
        (lambda ()
          (run-streaming cmd
            :on-idle
            (lambda (proc idle-secs)
              (when (> idle-secs 0.5)
                (error 'boom "idle callback failure")
              ) ;when
            ) ;lambda
            :timeout 30
          ) ;run-streaming
        ) ;lambda
        (lambda (tag . args) tag)
      ) ;catch
    ) ;lambda
  ) ;%check-no-orphan
  =>
  'boom
) ;check

;; 回归（#1814）：子进程关闭 stdout 但仍存活，排空后剩余时间耗尽，
;; 结算等待超时时必须强杀而非只返回 #f
(check
  (%check-no-orphan "os.close(1)\nimport time\ntime.sleep(30)\n"
    (lambda (cmd) (run-streaming cmd :on-stdout (lambda (l) #f) :timeout 1))
  ) ;%check-no-orphan
  =>
  #f
) ;check

(check-report)
