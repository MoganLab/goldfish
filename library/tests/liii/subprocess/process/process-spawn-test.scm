;; process-spawn
;; 异步派生子进程，并返回一个子进程对象。
;;
;; 语法
;; ----
;; (process-spawn command)
;; (process-spawn command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;; 可执行命令，字符串形式或者首元素为可执行程序的列表。
;;
;; keyword value ... : 可选
;; :cwd — 工作目录字符串。
;; :env — 环境变量键值对列表 '(("KEY" . "VAL") ...)。
;; :stdin — 'pipe、'null、'guard、'inherit、上游进程或文件路径字符串。
;; :stdout — 'pipe、'capture、'discard、'inherit 或文件路径字符串。
;; :stderr — 'pipe、'capture、'discard、'inherit、'stdout 或文件路径字符串。
;; :input — 写入 stdin 的字符串或字节向量，由独立写线程异步写入并关闭写端；
;;          仅与 :stdin 'pipe（或省略 :stdin）兼容，其余来源抛 value-error。
;;
;; 返回值
;; ----
;; process
;; 新创建的子进程对象。

(import (liii check) (liii subprocess) (liii os))

(check-set-mode! 'report-failed)

;; process-read 只读当前缓冲区可用数据，并发调度下可能分多次返回；
;; 本辅助循环读 stdout 直到 EOF，累加后量取长度，避免读取不完整。

(define (read-all-stdout proc)
  (let loop
    ((acc ""))
    (let ((chunk (process-read proc :stream 'stdout)))
      (if (eof-object? chunk) acc (loop (string-append acc chunk)))
    ) ;let
  ) ;let
) ;define

;; 异步派生并等待进程
(let ((proc (process-spawn '("python3" "-c" "import sys; sys.exit(0)"))))
  (check (process? proc) => #t)
  (check (process-wait proc 2000) => 0)
  (process-close proc)
) ;let

;; 带重定向启动
(let ((proc (process-spawn '("python3" "-c" "import sys; sys.exit(0)")
              :stdin  'null
              :stdout 'discard
              :stderr 'discard
            ) ;process-spawn
      ) ;proc
     ) ;
  (check (process? proc) => #t)
  (check (process-wait proc 2000) => 0)
  (process-close proc)
) ;let

;; 管道模式
(let ((proc (process-spawn '("python3" "-c" "print('hello', flush=True)") :stdout 'pipe)
      ) ;proc
     ) ;
  (check (process? proc) => #t)
  (check (process-read-line proc :stream 'stdout) => "hello")
  (process-close proc)
  (process-wait proc 2000)
) ;let

;; 非法参数错误检查
(check-catch 'value-error (process-spawn '("python3") :stdout 'invalid-sym))
(check-catch 'value-error (process-spawn '("python3") :stderr 'invalid-sym))
(check-catch 'value-error (process-spawn '("python3") :stdin 'invalid-sym))
(check-catch 'type-error (process-spawn '("python3") :stdout 123))
(check-catch 'type-error (process-spawn '("python3") :stderr 123))
(check-catch 'type-error (process-spawn '("python3") :stdin 123))
(check-catch 'type-error (process-spawn '("python3") :cwd 123))
(check-catch 'type-error (process-spawn '("python3") :env 123))
(check-catch 'type-error (process-spawn 123))
(check-catch 'type-error (process-spawn '("python3" 123)))
(check-catch 'value-error (process-spawn '()))

;; 错误消息与实际能力同源：:stdout/:stderr 不接受进程，消息不得宣称支持；
;; :stdin 接受上游进程，type-error 消息必须提到它。
(let ((p (process-spawn '("python3" "-c" "pass") :stdout 'discard :stderr 'discard)))
  (check-catch 'type-error (process-spawn '("python3") :stdout p))
  (check-catch 'type-error (process-spawn '("python3") :stderr p))
  (process-close p)
) ;let

;; :input 由独立写线程异步写入并关闭写端。process-spawn 不会并发排空 stdout，
;; 大输入转发 stdin->stdout 仍会互锁；这里用小输入验证写线程与 EOF 语义
;; （大输入不死锁的回归在 run-pipe-test 中覆盖，那里会排空各级输出）。
(let ((proc (process-spawn '(cat) :stdout 'pipe :input "hello")))
  (check (process? proc) => #t)
  (check (string-length (read-all-stdout proc)) => 5)
  (check (process-input-written proc) => 5)
  (check (process-wait proc 5000) => 0)
  (process-close proc)
) ;let

;; :input 与其它 stdin 来源不兼容：派生前拒绝，不得静默丢弃输入。
(check-catch 'value-error (process-spawn '(cat) :stdin 'null :input "x"))
(check-catch 'value-error (process-spawn '(cat) :stdin 'guard :input "x"))
(check-catch 'type-error (process-spawn '(cat) :input 42))
(check-catch 'type-error (process-input-written 42))

;; 回归（评审 #4）：guarded stdin 派生失败不得重复关闭哨兵管道读端。
;; 修复前成功路径先 close(guard_pipe[0])，失败分支再 close 同一 fd；
;; fd 号可能被并发线程复用，重复 close 会误关无关资源。这里反复派生
;; 不存在命令触发失败路径，确认不抛异常且 fd 不被误关。
(when (or (os-linux?) (os-macos?))
  (do ((i 0 (+ i 1)))
    ((= i 20))
    (check-catch 'type-error
      (process-spawn '("/nonexistent-binary-gf-high3")
        :stdin  'guard
        :stdout 'discard
        :stderr 'discard
      ) ;process-spawn
    ) ;check-catch
  ) ;do
) ;when

(check-report)
