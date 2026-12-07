;; run-either
;; 执行命令并返回标准输出或错误信息。
;;
;; 语法
;; ----
;; (run-either command)
;; (run-either command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;;
;; keyword value ... : 可选
;; :cwd — 工作目录。
;; :env — 环境变量覆盖。
;; :input — 写入子进程 stdin 的字符串或字节向量，其余类型抛 type-error。
;; :timeout — 超时时间（秒）。
;; :stdout — 'capture、'discard 或文件路径。
;; :stderr — 'capture、'stdout、'discard 或文件路径。
;; :stdin — 文件路径、'null、'guard 或 'inherit。
;; 'guard 时向子进程 stdin 写入哨兵字节并监控：子进程实际读取 stdin
;; 时抛 'stdin-read 异常；不读取 stdin 的命令正常执行。
;; 'inherit 真直通宿主 stdin（issue #1816，正向用例见
;; run-stdin-inherit-test.scm）。
;; 显式 :stdin（'guard / 'null / 'discard / 'inherit / 文件路径）不可与
;; :input 同时使用（参数矛盾），抛 value-error；仅 #f 可配 :input。
;; 'pipe 单独使用与上游 <process> 在 run 路径不受支持，显式抛错而非
;; 静默忽略（run 非交互，属 run-pipe / process-spawn 职责）。
;;
;; 返回值
;; ----
;; Either
;; 成功时返回 Right（内含标准输出字符串），
;; 失败时返回 Left（内含 <process-error> 记录）。

(import (liii check)
  (liii either)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (srfi srfi-1)
  (scheme file)
) ;import

(when (or (os-linux?) (os-macos?))
  ;; basic success
  (check (either-right? (run-either "echo hello" :stdout 'capture)) => #t)
  (check (to-right (run-either "echo hello" :stdout 'capture)) => "hello\n")
  (check (either-right? (run-either '(echo "hello") :stdout 'capture)) => #t)
  (check (to-right (run-either '(echo "hello") :stdout 'capture)) => "hello\n")

  ;; basic failure
  (check (either-left? (run-either "false")) => #t)
  (let ((err (to-left (run-either "false"))))
    (check (process-error? err) => #t)
    (check (process-error-code err) => 1)
    (check (string? (process-error-stderr err)) => #t)
    (check (string? (process-error-stdout err)) => #t)
    (check (process-error-command err) => "false")
    (check (string? (process-error-message err)) => #t)
  ) ;let

  ;; failure with stderr
  (check (either-left? (run-either "ls /nonexistent" :stderr 'capture)) => #t)
  (let ((err (to-left (run-either "ls /nonexistent" :stderr 'capture))))
    (check (process-error? err) => #t)
    (check (number? (process-error-code err)) => #t)
    (check (string? (process-error-stderr err)) => #t)
    (check (> (string-length (process-error-stderr err)) 0) => #t)
    (check (process-error-command err) => "ls /nonexistent")
    (check (string-contains? (process-error-message err) "nonexistent") => #t)
  ) ;let

  ;; :cwd
  (check (either-right? (run-either "pwd" :cwd "/tmp" :stdout 'capture)) => #t)
  (check
    (let ((out (to-right (run-either "pwd" :cwd "/tmp" :stdout 'capture))))
      (or (string=? out "/tmp\n") (string=? out "/private/tmp\n"))
    ) ;let
    =>
    #t
  ) ;check

  ;; :env
  (let ((result (run-either '(env) :env '(("FOO" . "bar")) :stdout 'capture)))
    (check (either-right? result) => #t)
    (check (string-contains? (to-right result) "FOO=bar") => #t)
  ) ;let

  ;; :input
  (check (either-right? (run-either "cat" :input "hello world" :stdout 'capture))
    =>
    #t
  ) ;check
  (check (to-right (run-either "cat" :input "hello world" :stdout 'capture))
    =>
    "hello world"
  ) ;check

  ;; :stdout to file
  (let ((tmpfile "/tmp/gf-run-either-stdout-test.txt"))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-either "echo hello" :stdout tmpfile)) => #t)
    (check (to-right (run-either "echo hello" :stdout tmpfile)) => "")
    (check (path-read-text tmpfile) => "hello\n")
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :stdout 'discard
  (check (either-right? (run-either "echo hello" :stdout 'discard)) => #t)
  (check (to-right (run-either "echo hello" :stdout 'discard)) => "")

  ;; :stderr 'stdout
  (check (either-right? (run-either "echo hello" :stderr 'stdout :stdout 'capture))
    =>
    #t
  ) ;check
  (check (to-right (run-either "echo hello" :stderr 'stdout :stdout 'capture))
    =>
    "hello\n"
  ) ;check

  ;; :stderr 'discard
  (check (either-right? (run-either "echo hello" :stderr 'discard)) => #t)
  (check (to-right (run-either "echo hello" :stderr 'discard)) => "hello\n")

  ;; list form with symbol head
  (check (either-right? (run-either '(printf "%s" "hello world") :stdout 'capture))
    =>
    #t
  ) ;check
  (check (to-right (run-either '(printf "%s" "hello world") :stdout 'capture))
    =>
    "hello world"
  ) ;check
) ;when

(when (os-windows?)
  ;; basic success
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-out-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-either "python3 -c pass" :stdout tmpfile :stderr 'discard))
      =>
      #t
    ) ;check
    (check (to-right (run-either "python3 -c pass" :stdout tmpfile :stderr 'discard))
      =>
      ""
    ) ;check
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; basic failure
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-out2-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-left? (run-either "python3 -c 1/0" :stdout tmpfile :stderr 'discard))
      =>
      #t
    ) ;check
    (let ((err (to-left (run-either "python3 -c 1/0" :stdout tmpfile :stderr 'discard))))
      (check (process-error? err) => #t)
      (check (number? (process-error-code err)) => #t)
      (check (string? (process-error-stderr err)) => #t)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :cwd
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-cwd-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-either "python3 -c pass"
                            :cwd    (os-temp-dir)
                            :stdout tmpfile
                            :stderr 'discard
                          ) ;run-either
           ) ;either-right?
      =>
      #t
    ) ;check
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :env
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-env-win.txt"))
        (path-env (getenv "PATH"))
       ) ;
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check
      (either-right?
        (run-either "python3 -c pass"
          :env    `(("FOO" . "bar") ("PATH" . ,path-env))
          :stdout tmpfile
          :stderr 'discard
        ) ;run-either
      ) ;either-right?
      =>
      #t
    ) ;check
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :stdout to file
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-file-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-either "python3 -c print('hello')" :stdout tmpfile :stderr 'discard)
           ) ;either-right?
      =>
      #t
    ) ;check
    (check (to-right (run-either "python3 -c print('hello')" :stdout tmpfile :stderr 'discard)
           ) ;to-right
      =>
      ""
    ) ;check
    (check (path-read-text tmpfile) => "hello\n")
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :stdout 'discard
  (check (either-right? (run-either "python3 -c pass" :stdout 'discard :stderr 'discard))
    =>
    #t
  ) ;check
  (check (to-right (run-either "python3 -c pass" :stdout 'discard :stderr 'discard))
    =>
    ""
  ) ;check

  ;; list form with symbol head
  (run-set! 'pypass "python3")
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-either-list-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-either '(pypass "-c" "print('hello world')")
                            :stdout tmpfile
                            :stderr 'discard
                          ) ;run-either
           ) ;either-right?
      =>
      #t
    ) ;check
    (check (to-right (run-either '(pypass "-c" "print('hello world')")
                       :stdout tmpfile
                       :stderr 'discard
                     ) ;run-either
           ) ;to-right
      =>
      ""
    ) ;check
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let
) ;when

;; 参数校验异常测试
(check-catch 'type-error (run-either "true" :env '((#\a . "1"))))
(check-catch 'type-error (run-either "true" :env '((42 . "1"))))
(check-catch 'type-error (run-either "true" :env '(("FOO" . 42))))
(check-catch 'type-error (run-either "true" :env '(42)))
(check-catch 'type-error (run-either "true" :env 42))
(check-catch 'value-error (run-either "true" :stdout 'invalid-mode))
(check-catch 'type-error (run-either "true" :stdout 123))
(check-catch 'value-error (run-either "true" :stderr 'invalid-mode))
(check-catch 'type-error (run-either "true" :stderr 123))
(check-catch 'value-error (run-either "true" :stdin 'invalid-mode))
(check-catch 'type-error (run-either "true" :stdin 123))

;; 回归（#1816）：'pipe 单独使用在 run 路径无意义，必须派生前抛
;; value-error；'inherit 已真直通宿主 stdin（正向用例见
;; run-stdin-inherit-test.scm）；上游 <process> 由归一化报 type-error 拒绝。
(check-catch 'value-error (run-either "true" :stdin 'pipe))
(check-catch 'type-error (run-either "true" :cwd 123))

;; 回归（#1815）：run-either 必须在派生前校验 :timeout，非数字报 type-error、
;; 非正数报 value-error，而非静默降级为“无超时”。
(check-catch 'type-error (run-either "true" :timeout "abc"))
(check-catch 'type-error (run-either "true" :timeout 'oops))
(check-catch 'value-error (run-either "true" :timeout -5))
(check-catch 'value-error (run-either "true" :timeout 0))

;; 回归测试（issue #1741）：fold 的 C 循环回调内多轮 run-either。
;; g_fold 用 s7_call 回调用户闭包，闭包体经 cond 优化为 fx；
;; fx 包装的 semisafe C 函数（g_subprocess-run-values）内部会再进 eval，
;; 改写 sc->code。op_cond1_simple 在 fx_call 后继续用 sc->code 遍历子句，
;; 在被改写的指针上 cdr/is_pair 读垃圾（UBSan: misaligned access，
;; 特定编译器布局下 SIGSEGV）。修复：fx_call 前后保存/恢复 sc->code。
;; 此处两轮以上子进程调用才会触发，单轮不触发。
(when (or (os-linux?) (os-macos?))
  (let ((results
          (fold (lambda (cmd acc) (cons (run-either cmd :stdin 'null :stdout 'capture) acc))
            '()
            '("echo one" "echo two" "echo three")
          ) ;fold
        ) ;results
       ) ;
    (check (length results) => 3)
    (check (either-right? (car results)) => #t)
    (check (to-right (car results)) => "three\n")
    (check (to-right (cadr results)) => "two\n")
    (check (to-right (caddr results)) => "one\n")
  ) ;let
  ;; 同型路径：回调内 catch 包裹 run-either（goldtest 串行模式的真实形态）
  (let ((results
          (fold
            (lambda (cmd acc)
              (cons (catch #t
                      (lambda ()
                        (run-either cmd :stdin 'null :stdout 'capture :stderr 'stdout :timeout 300)
                      ) ;lambda
                      (lambda args #f)
                    ) ;catch
                acc
              ) ;cons
            ) ;lambda
            '()
            '("echo one" "echo two")
          ) ;fold
        ) ;results
       ) ;
    (check (length results) => 2)
    (check (either-right? (car results)) => #t)
    (check (to-right (car results)) => "two\n")
  ) ;let
) ;when

;; guarded stdin（Linux/macOS）：实际读取交互 stdin 时抛 'stdin-read，
;; 不读取的命令不受影响；显式文件输入不触发拦截。
(when (or (os-linux?) (os-macos?))
  (check-catch 'stdin-read
    (run-either '(cat) :stdin 'guard :stdout 'capture :timeout 10)
  ) ;check-catch
  (check (either-right? (run-either "true" :stdin 'guard :timeout 10)) => #t)
  (check (to-right (run-either '(cat) :input "guard-safe" :stdout 'capture))
    =>
    "guard-safe"
  ) ;check

  ;; 回归（缺陷 3）：:stdin 'guard 与 :input 互斥，必须在 Scheme 层报
  ;; value-error。修复前输入被静默丢弃，子进程读到哨兵字节后反被误报
  ;; 为 'stdin-read，错误指向完全错误的方向。
  (check-catch 'value-error (run-either "cat" :stdin 'guard :input "data"))
  (check-catch 'value-error
    (run-either '(cat) :stdin 'guard :input "data" :stdout 'capture :timeout 5)
  ) ;check-catch
  ;; 单独使用 :input 不受影响（隐式 stdin 由 input 管道接管）。
  (check (to-right (run-either '(cat) :input "only-input" :stdout 'capture))
    =>
    "only-input"
  ) ;check

  ;; 回归（评审 #1）：其余显式 :stdin 模式 + :input 同样静默丢数据，
  ;; 必须在派生前统一报 value-error。
  (for-each (lambda (mode)
              (check-catch 'value-error
                (run-either "cat" :stdin mode :input "DATA" :stdout 'capture)
              ) ;check-catch
            ) ;lambda
    '(null discard inherit "/dev/null")
  ) ;for-each

  ;; 回归（评审 #3）：非法 :input 类型在派生前报 type-error，不被静默忽略。
  (check-catch 'type-error (run-either "cat" :input 42 :stdout 'capture))
  (check-catch 'type-error (run-either "cat" :input '("a" "b") :stdout 'capture))
  ;; bytevector 输入正常生效。
  (check (to-right (run-either '(cat) :input (bytevector 65 66) :stdout 'capture))
    =>
    "AB"
  ) ;check
) ;when

(check-report)
