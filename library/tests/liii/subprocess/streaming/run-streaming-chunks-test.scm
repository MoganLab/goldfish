;; run-streaming-chunks
;; 以块级流式回调方式执行命令，stdout/stderr 合并到同一管道，
;; 按原始字节块回调，保留两个流的写入顺序。
;;
;; 语法
;; ----
;; (run-streaming-chunks command)
;; (run-streaming-chunks command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;; 待执行的命令。
;;
;; keyword value ... : 可选
;; :on-chunk — 输出字节块回调过程 (lambda (chunk) ...)。
;; :cwd — 工作目录。
;; :env — 环境变量键值对列表。
;; :timeout — 超时时间（秒）。
;;
;; 返回值
;; ----
;; integer 或 #f
;; 子进程退出码，0 表示正常退出；超时强杀时返回 #f。
;; 回调抛异常时终止子进程并关闭管道，异常继续向外传播。

(import (liii base)
  (liii check)
  (liii os)
  (liii subprocess)
  (liii subprocess run)
  (liii string)
  (liii tempfile)
  (liii go)
  (liii time)
  (scheme base)
  (scheme file)
  (scheme time)
) ;import

;; 后台延时 abort：sleep 0.3s 后向通道发 'abort（命名函数以便经 go 宏源码运输到 worker）

(define (delay-abort ch)
  (sleep 0.3)
  (chan-send! ch 'abort 0)
) ;define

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
  (let-values (((port path) (make-temp-file "gf-chunks-" ".pid")))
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

;; Windows 上子进程 stdout 为文本模式时按 CRLF 输出，规范化后再比较。

(define (norm-chunk-text s)
  (string-replace s "\r\n" "\n")
) ;define

;; 基本用法：收集全部输出块
(let* ((chunks '())
       (code
         (run-streaming-chunks '("python3" "-c" "print('hello')")
           :on-chunk (lambda (c) (set! chunks (cons c chunks)))
         ) ;run-streaming-chunks
       ) ;code
      ) ;
  (check code => 0)
  (check (norm-chunk-text (string-join (reverse chunks) "")) => "hello\n")
) ;let*

;; stdout/stderr 合并后保留写入顺序
(let* ((chunks '())
       (child-code (string-append "import sys\n" "print('out-1', flush=True)\n"
                     "sys.stderr.write('err-1\\n')\n" "sys.stderr.flush()\n"
                     "print('out-2', flush=True)\n"
                   ) ;string-append
       ) ;child-code
       (code
         (run-streaming-chunks `("python3" "-c" ,child-code)
           :on-chunk (lambda (c) (set! chunks (cons c chunks)))
         ) ;run-streaming-chunks
       ) ;code
       (text (string-join (reverse chunks) ""))
      ) ;
  (check code => 0)
  (check (norm-chunk-text text) => "out-1\nerr-1\nout-2\n")
) ;let*

;; 无回调时仅等待退出码
(let ((code (run-streaming-chunks '("python3" "-c" "print('ignored')"))))
  (check code => 0)
) ;let

;; 非零退出码透传
(let ((code (run-streaming-chunks '("python3" "-c" "import sys; sys.exit(3)"))))
  (check code => 3)
) ;let

;; 超时强杀并返回 #f，已产生的输出仍回调
(let* ((chunks '())
       (ret
         (run-streaming-chunks '("python3"
                                 "-c"
                                 "import time; print('first', flush=True); time.sleep(10)")
           :on-chunk (lambda (c) (set! chunks (cons c chunks)))
           :timeout  0.5
         ) ;run-streaming-chunks
       ) ;ret
      ) ;
  (check ret => #f)
  (check (string-contains (string-join (reverse chunks) "") "first") => #t)
) ;let*

;; :should-abort? 立即中止：sleep 5s 的命令，300ms 后后台协程经 channel 发信号，
;; 循环在 50ms 轮询点探测到后强杀进程树并返回 'aborted（不等自然退出）。
;; 注：go worker 是独立 s7 会话，副作用不回传，须用 channel 传信号
(let* ((sig (make-chan 1))
       (t (go (delay-abort sig)))
       (start (current-jiffy))
       (ret (run-streaming-chunks '("python3" "-c" "import time; time.sleep(5)")
              :should-abort? (lambda () (chan-try-recv! sig #f))
              :timeout       30
            ) ;run-streaming-chunks
       ) ;ret
       (elapsed (/ (- (current-jiffy) start) (jiffies-per-second)))
      ) ;
  (check ret => 'aborted)
  (check-true (< elapsed 3))
) ;let*

;; 中止前已产生的输出仍回调（对齐上游：aborted 命令保留已产生输出）
(let* ((chunks '())
       (sig (make-chan 1))
       (t (go (delay-abort sig)))
       (ret
         (run-streaming-chunks '("python3"
                                 "-c"
                                 "import time; print('first', flush=True); time.sleep(5)")
           :on-chunk      (lambda (c) (set! chunks (cons c chunks)))
           :should-abort? (lambda () (chan-try-recv! sig #f))
         ) ;run-streaming-chunks
       ) ;ret
      ) ;
  (check ret => 'aborted)
  (check-true (string-contains (string-join (reverse chunks) "") "first"))
) ;let*

;; 全程不触发中止时行为不变：正常返回退出码
(let* ((sig (make-chan 1))
       (ret (run-streaming-chunks '("python3" "-c" "print('ok')")
              :should-abort? (lambda () (chan-try-recv! sig #f))
            ) ;run-streaming-chunks
       ) ;ret
      ) ;
  (check ret => 0)
) ;let*

;; 错误参数检查
(check-catch 'type-error
  (run-streaming-chunks '("python3" "-c" "pass") :on-chunk "not-a-procedure")
) ;check-catch

(check-catch 'type-error
  (run-streaming-chunks '("python3" "-c" "pass") :should-abort? "not-a-procedure")
) ;check-catch

(check-catch 'type-error
  (run-streaming-chunks '("python3" "-c" "pass") :timeout "not-a-number")
) ;check-catch

(check-catch 'value-error
  (run-streaming-chunks '("python3" "-c" "pass") :timeout -1)
) ;check-catch

;; 回归（#1814）：on-chunk 抛异常时 dynamic-wind 清理强杀子进程并关闭管道，
;; 异常继续向外传播（子进程先写 pid 再输出，回调触发时 pid 必已落盘）
(check
  (%check-no-orphan "print('hello', flush=True)\nimport time; time.sleep(30)\n"
    (lambda (cmd)
      (catch #t
        (lambda ()
          (run-streaming-chunks cmd
            :on-chunk (lambda (c) (error 'boom "chunk callback failure"))
            :timeout  30
          ) ;run-streaming-chunks
        ) ;lambda
        (lambda (tag . args) tag)
      ) ;catch
    ) ;lambda
  ) ;%check-no-orphan
  =>
  'boom
) ;check

;; 回归（#1814）：should-abort? 抛异常同样强杀（首次轮询就抛时子进程
;; 可能尚未写入 pid，此时只需验证无残留；用 sleep 后的计数器延迟抛错，
;; 确保子进程已完成启动并写入 pid）
(check
  (%check-no-orphan "import time; time.sleep(30)\n"
    (lambda (cmd)
      (let ((calls 0))
        (catch #t
          (lambda ()
            (run-streaming-chunks cmd
              :should-abort?
              (lambda ()
                (set! calls (+ calls 1))
                (when (> calls 20)
                  (error 'boom "abort callback failure")
                ) ;when
                #f
              ) ;lambda
              :timeout 30
            ) ;run-streaming-chunks
          ) ;lambda
          (lambda (tag . args) tag)
        ) ;catch
      ) ;let
    ) ;lambda
  ) ;%check-no-orphan
  =>
  'boom
) ;check

;; 回归（#1814）：子进程关闭 stdout 但仍存活，排空后剩余时间耗尽，
;; finish! 等待超时时必须强杀而非只返回 #f
(check
  (%check-no-orphan "os.close(1)\nimport time\ntime.sleep(30)\n"
    (lambda (cmd) (run-streaming-chunks cmd :on-chunk (lambda (c) #f) :timeout 1))
  ) ;%check-no-orphan
  =>
  #f
) ;check

(check-report)
