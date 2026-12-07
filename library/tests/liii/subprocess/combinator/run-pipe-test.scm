;; run-pipe
;; 将多个命令串联为管道（替代 shell 的 |）。
;;
;; 语法
;; ----
;; (run-pipe command ...)
;; (run-pipe command ... keyword value ...)
;;
;; 参数
;; ----
;; command ... : 多个命令。
;;
;; keyword value ... : 可选
;; :cwd、:env、:timeout — 共享选项。
;; :input — 写入首级 stdin 的字符串或字节向量（其余类型抛 type-error）；
;; :stdin — 首级输入（文件路径、'null 等）。
;; 后续各级 stdin 直连上一级 stdout，并发执行，不受首级输入限制。
;; 显式 :stdin（'guard / 'null / 'discard / 'inherit / 文件路径）不可与
;; :input 同时使用（参数矛盾），抛 value-error；仅 #f / 'pipe 可配 :input。
;; :stdin 'inherit 不是 run-pipe 的合法模式（抛 value-error）。
;; run-pipe 非交互：'pipe 必须搭配 :input，单独使用抛 value-error。
;; :stderr — 各级 stderr 的处理：'capture（默认，收集各级 stderr，成功时丢弃，
;; 失败时写入 <process-error>）、'inherit（各级 stderr 直通宿主 stderr，与
;; shell `a | b` 一致，不收集，失败时 <process-error> 的 stderr 为空）或
;; 'discard（各级 stderr 丢弃，不收集）。
;;
;; 返回值
;; ----
;; Either
;; 成功时返回 Right（内含管道最后一级的 stdout 字符串），
;; 失败时返回 Left（内含 <process-error> 记录）。
;; 无显式输入时首级 stdin 受监控；首级实际读取交互 stdin 时
;; 抛 'stdin-read 异常并终止整条管道。

(import (scheme base)
  (scheme file)
  (scheme process-context)
  (scheme time)
  (liii check)
  (liii either)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (liii subprocess run)
  (liii time)
) ;import

(when (or (os-linux?) (os-macos?))
  (check (either-right? (run-pipe "echo hello world" '(grep "hello"))) => #t)
  (check (to-right (run-pipe "echo hello world" '(grep "hello")))
    =>
    "hello world\n"
  ) ;check
  (check (either-right? (run-pipe '(printf "a\nb\nc") '(grep "a") '(wc "-l")))
    =>
    #t
  ) ;check
  (check
    (string-trim-both (to-right (run-pipe '(printf "a\nb\nc") '(grep "a") '(wc "-l")))
    ) ;string-trim-both
    =>
    "1"
  ) ;check
  (check (either-right? (run-pipe "echo hello")) => #t)
  (check (to-right (run-pipe "echo hello")) => "hello\n")

  (let ((res (run-pipe "echo hello" '(false))))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => '(false))
    ) ;let
  ) ;let
) ;when

(when (os-windows?)
  (check (either-right? (run-pipe "python3 -c \"print('hello world')\""
                          "python3 -c \"import sys; print(sys.stdin.read().strip())\""
                        ) ;run-pipe
         ) ;either-right?
    =>
    #t
  ) ;check
  (check (string-trim-both (to-right (run-pipe "python3 -c \"print('hello world')\""
                                       "python3 -c \"import sys; print(sys.stdin.read().strip())\""
                                     ) ;run-pipe
                           ) ;to-right
         ) ;string-trim-both
    =>
    "hello world"
  ) ;check
  (check (either-right? (run-pipe "python3 -c pass")) => #t)
  (let ((res (run-pipe "python3 -c \"print('hello')\"" "python3 -c 1/0")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
) ;when

;; 回归：大中间输出（超过管道缓冲区）经 run-pipe 不得死锁。
;; 此前 Windows 在子进程启动前一次性 WriteFile 全部 input，
;; input 超过 4KB 管道缓冲区即死锁（如 git log | grep 的 25KB 中间结果）。
;; 用 python3 生成 64KB 输出再管道过滤，跨平台验证。
(when (os-windows?)
  (let* ((big (run-pipe "python3 -c \"print('x' * 65536)\""
                "python3 -c \"import sys; print(len(sys.stdin.read().strip()))\""
                :timeout 30
              ) ;run-pipe
         ) ;big
        ) ;
    (check (either-right? big) => #t)
    (check (string-trim-both (to-right big)) => "65536")
  ) ;let*
) ;when

;; 并发大输出回归（Linux/macOS）：中间结果超过管道缓冲区（64KB）不得
;; 死锁或截断；后续各级 stdin 真实来自上一级 stdout。
(when (or (os-linux?) (os-macos?))
  (let ((big (run-pipe '(python3 "-c" "print('x' * 200000)")
               '(python3 "-c"
                  "import sys; print(len(sys.stdin.read().strip()))")
               :timeout 30
             ) ;run-pipe
        ) ;big
       ) ;
    (check (either-right? big) => #t)
    (check (string-trim-both (to-right big)) => "200000")
  ) ;let

  ;; 首级实际读取交互 stdin：抛 'stdin-read 并终止管道（不得挂起/静默 EOF）。
  (check-catch 'stdin-read (run-pipe '(cat) '(wc "-l") :timeout 10))

  ;; 后续级读管道 stdin 不受限制；首级不读时整条管道正常。
  (check (to-right (run-pipe '(printf "x\ny\n") '(cat) '(cat) :timeout 10))
    =>
    "x\ny\n"
  ) ;check

  ;; :input 显式输入与 :stdin 'null 均正常，不触发拦截。
  (check
    (string-trim-both (to-right (run-pipe '(cat) '(wc "-l") :input "a\nb\nc\n")))
    =>
    "3"
  ) ;check
  (check
    (string-trim-both (to-right (run-pipe '(cat) '(wc "-c") :stdin 'null)))
    =>
    "0"
  ) ;check

  ;; 回归（缺陷 3）：:stdin 'guard 与 :input 互斥，必须在派生任何进程前
  ;; 报 value-error。修复前显式 :stdin 'guard 压过 :input，输入被静默
  ;; 丢弃且不报错，只回显哨兵字节（Right " "）。
  (check-catch 'value-error (run-pipe '(cat) :stdin 'guard :input "data"))
  (check-catch 'value-error
    (run-pipe '(cat) '(wc "-l") :stdin 'guard :input "a\nb\nc\n" :timeout 5)
  ) ;check-catch

  ;; 回归（评审 #1）：其余显式 :stdin 模式 + :input 同样静默丢数据，
  ;; 必须在派生任何进程前统一报 value-error。
  (for-each
    (lambda (mode)
      (check-catch 'value-error
        (run-pipe '(cat) :stdin mode :input "DATA" :timeout 5)
      ) ;check-catch
    ) ;lambda
    '(null discard "/dev/null")
  ) ;for-each

  ;; 回归（评审 #3）：非法 :input 类型必须在派生前报 type-error。
  ;; 修复前首级派生成功后才在 process-write-stdin 报错，首级成为孤儿。
  (check-catch 'type-error (run-pipe '(cat) :input 42 :timeout 5))
  (check-catch 'type-error (run-pipe '(sleep "30") '(cat) :input 42 :timeout 5))
  ;; bytevector 输入正常生效。
  (check (to-right (run-pipe '(cat) :input (bytevector 65 66) :timeout 5))
    =>
    "AB"
  ) ;check

  ;; issue #1818：:cwd 与命令内 cd 可共存，二者都在子进程内生效，
  ;; 不再抛 value-error（启发式冲突检查不可靠，已取消）。
  ;; 字符串命令经 wordexp 拆分，cd 在 Unix 是 builtin 无可执行文件，
  ;; 故用 sh -c 包装，让 cd 真正在子 shell 内执行。:cwd 用两个平台都
  ;; 存在的根目录 "/"，避免 macOS 缺 /home 导致派生失败。
  (check (run-pipe '(sh "-c" "cd /tmp") :cwd "/" :stdout 'discard) => 0)
  (check (run-pipe '(true) '(sh "-c" "cd /tmp") :cwd "/" :stdout 'discard) => 0)
  ;; '(cd "/tmp") 派生会因找不到 cd 可执行文件返回非 0 退出码，
  ;; 但不应在派生前被 :cwd 冲突检查拦截。
  (check (integer? (run-pipe '(cd "/tmp") :cwd "/")))

  ;; 回归（评审 #2）：部分派生失败不得泄漏已派生子进程。
  ;; 首级写 pid 后长睡眠，次级命令不存在导致派生中途报错；
  ;; dynamic-wind 清理必须终止首级：若 pid 已写出则 kill -0 必须失败；
  ;; 若首级在写 pid 前即被终止（无文件）同样无孤儿。
  (let ((tmp (string-append (os-temp-dir)
               "/gf-run-pipe-leak-"
               (number->string (getpid))
               ".pid"
             ) ;string-append
        ) ;tmp
       ) ;
    (when (file-exists? tmp)
      (delete-file tmp)
    ) ;when
    (dynamic-wind (lambda () #f)
      (lambda ()
        (check-catch 'type-error
          (run-pipe (list 'sh "-c" (string-append "echo $$ > " tmp "; exec sleep 30"))
            '("/nonexistent-dir-gf-1417/cmd")
            :timeout 60
          ) ;run-pipe
        ) ;check-catch
        ;; 给首级（若仍存活）写出 pid 的时间窗口
        (let loop
          ((n 0))
          (when (and (not (file-exists? tmp)) (< n 20))
            (sleep 0.05)
            (loop (+ n 1))
          ) ;when
        ) ;let
        (when (file-exists? tmp)
          (let ((pid (string->number (string-trim-both (path-read-text tmp)))))
            (check (integer? pid) => #t)
            ;; kill -0 非零：进程已不存在（孤儿泄漏则为零，断言失败）
            (check
              (zero? (os-call (string-append "kill -0 " (number->string pid) " 2>/dev/null")))
              =>
              #f
            ) ;check
          ) ;let
        ) ;when
      ) ;lambda
      (lambda () (when (file-exists? tmp) (delete-file tmp)))
    ) ;dynamic-wind
  ) ;let

  ;; 回归（评审 #4）：孙进程持有末级 stdout 写端时，末级退出即收尾，
  ;; 不得等真实管道 EOF（修复前无 :timeout 会无限阻塞）。后台 sleep 3
  ;; 持有写端，直接子进程立即退出；阈值 2.0s 留足裕量（修复前 ≥3s）。
  (let* ((t0 (current-second))
         (res (run-pipe '(sh "-c" "sleep 3 & echo hi") :timeout 10))
         (elapsed (- (current-second) t0))
        ) ;
    (check (to-right res) => "hi\n")
    (check (< elapsed 2.0) => #t)
  ) ;let*

  ;; 超时：整条管道被终止，返回 Left（退出码 -1）。
  (let ((res (run-pipe '("sleep" "30") '(cat) :timeout 1)))
    (check (either-left? res) => #t)
    (check (process-error-code (to-left res)) => -1)
  ) ;let

  ;; 回归（缺陷 1）：早级慢失败 + 大 stderr（超过 64KB 管道缓冲区），
  ;; 末级先退出。等待早级期间必须持续排空 stderr，否则早级被背压
  ;; 卡死，到期后被误报超时（code -1）且真实退出码与 stderr 全丢。
  (let* ((cmd '(sh "-c" "sleep 0.3; printf '%0256000d' 0 >&2; exit 4"))
         (res (run-pipe cmd '(true) :timeout 15))
        ) ;
    (check (either-left? res) => #t)
    (check (process-error-code (to-left res)) => 4)
    (check (string-length (process-error-stderr (to-left res))) => 256000)
  ) ;let*

  ;; 回归（缺陷 2）：同上场景不带 :timeout，不得永久挂死。
  ;; 若回归复现（挂死），外层 run-either 的 :timeout 会在 20s 后 SIGKILL
  ;; 整个进程组（包含内层 gf 及其子进程），使断言失败而非挂起测试套件。
  ;; 不依赖 GNU timeout 命令（macOS 默认不提供），改用 :timeout 保护。
  ;; 内层结果写临时文件而非 stdout：gf eval 会回显末表达式值，
  ;; 污染 stdout 捕获。
  (let* ((tmp "/tmp/gf-run-pipe-1417.out")
         (script (string-append "(import (liii subprocess) (liii either) (liii path))"
                   " (let ((res (run-pipe '(sh \"-c\""
                   " \"sleep 0.3; printf '%0256000d' 0 >&2; exit 4\") '(true))))"
                   " (path-write-text \"" tmp "\""
                   " (string-append (number->string (process-error-code (to-left res)))"
                   " \" \""
                   " (number->string (string-length (process-error-stderr (to-left res)))))))"
                 ) ;string-append
         ) ;script
         (res
           (run-either (list (car (command-line)) "eval" script)
             :stdout  'capture
             :timeout 20
           ) ;run-either
         ) ;res
        ) ;
    (check (either-right? res) => #t)
    (check (path-read-text tmp) => "4 256000")
    (when (file-exists? tmp)
      (delete-file tmp)
    ) ;when
  ) ;let*

  ;; 回归（缺陷 4）：末级存活且无 IO 时等待循环必须阻塞，不得忙轮询。
  ;; 内层 gf 跑 2s 静默管道，外层用 python3 resource 统计内层 user CPU：
  ;; 修复前 ~1.7s（空转烧满单核），修复后 ~0.1s；阈值 1.0s 留足余量。
  (let* ((gf-path (car (command-line)))
         (tmp "/tmp/gf-run-pipe-1417-cpu.out")
         (script (string-append "(import (liii subprocess))"
                   " (run-pipe '(sleep \"2\") '(cat) :input \"x\" :timeout 10)"
                 ) ;string-append
         ) ;script
         ;; CPU 时间写临时文件而非 stdout：gf eval 会回显末表达式值污染 stdout。
         (py (string-append "import resource, subprocess, sys\n"
               "subprocess.run([sys.argv[1], 'eval', sys.argv[2]], check=False)\n"
               "open(sys.argv[3], 'w').write('%.3f'"
               " % resource.getrusage(resource.RUSAGE_CHILDREN).ru_utime)\n"
             ) ;string-append
         ) ;py
         (res (run-either (list "python3" "-c" py gf-path script tmp)
                :stdout  'discard
                :stderr  'discard
                :timeout 60
              ) ;run-either
         ) ;res
        ) ;
    (check (either-right? res) => #t)
    (check (< (string->number (path-read-text tmp)) 1.0) => #t)
    (when (file-exists? tmp)
      (delete-file tmp)
    ) ;when
  ) ;let*

  ;; 回归（缺陷 5）：成功路径的各级 stderr。
  ;; 默认 'capture：成功时早级 stderr 丢弃，内层宿主 stderr 无输出；
  ;; :stderr 'inherit：各级 stderr 直通宿主 stderr（shell `a | b` 语义）；
  ;; :stderr 'discard：丢弃，内层宿主 stderr 无输出。
  ;; 用内层 gf 脚本文件避免多层引号转义；%run-values 同时拿到 stdout 与 stderr。
  (let* ((gf-path (car (command-line)))
         (tmp "/tmp/gf-run-pipe-1417-stderr.scm")
         (run-inner (lambda (opts)
                      (path-write-text tmp
                        (string-append "(import (liii subprocess) (liii either))\n"
                          "(display (to-right (run-pipe '(sh \"-c\""
                          " \"printf early >&2; echo done\") '(cat) :timeout 10"
                          opts ")))\n"
                        ) ;string-append
                      ) ;path-write-text
                      (%run-values (list gf-path tmp) :stdout 'capture :stderr 'capture :timeout 30)
                    ) ;lambda
         ) ;run-inner
        ) ;
    ;; 默认 'capture：成功路径丢弃早级 stderr。
    (let-values (((out err code) (run-inner "")))
      (check code => 0)
      (check out => "done\n")
      (check (string-contains? err "early") => #f)
    ) ;let-values
    ;; :stderr 'inherit：早级 stderr 直通宿主 stderr，成功结果不变。
    (let-values (((out err code) (run-inner " :stderr 'inherit")))
      (check code => 0)
      (check out => "done\n")
      (check (string-contains? err "early") => #t)
    ) ;let-values
    ;; :stderr 'discard：丢弃，宿主 stderr 无输出。
    (let-values (((out err code) (run-inner " :stderr 'discard")))
      (check code => 0)
      (check out => "done\n")
      (check (string-contains? err "early") => #f)
    ) ;let-values
    ;; :stderr 仅接受 'capture / 'inherit / 'discard。
    (check-catch 'value-error (run-pipe '(true) :stderr 'tee))
    ;; 'inherit / 'discard 下不收集 stderr：失败仍带退出码，stderr 字段为空。
    (let ((res (run-pipe '(sh "-c" "printf boom >&2; exit 3")
                 '(cat)
                 :stderr  'inherit
                 :timeout 10
               ) ;run-pipe
          ) ;res
         ) ;
      (check (either-left? res) => #t)
      (check (process-error-code (to-left res)) => 3)
      (check (process-error-stderr (to-left res)) => "")
    ) ;let
    (when (file-exists? tmp)
      (delete-file tmp)
    ) ;when
  ) ;let*
) ;when

;; 回归（#1815）：run-pipe 必须在派生前校验 :timeout，非数字报 type-error、
;; 非正数报 value-error，而非静默降级为“无超时”或把负数当立即超时。
(check-catch 'type-error (run-pipe '(true) :timeout "abc"))
(check-catch 'type-error (run-pipe '(true) :timeout 'oops))
(check-catch 'value-error (run-pipe '(true) :timeout -5))
(check-catch 'value-error (run-pipe '(true) :timeout 0))

(check-report)
