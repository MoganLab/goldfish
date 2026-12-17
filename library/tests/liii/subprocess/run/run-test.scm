;; run
;; 执行命令并返回退出码。
;;
;; 语法
;; ----
;; (run command)
;; (run command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;; 字符串形式通过 wordexp 拆分后直接执行，列表形式以 symbol 开头。
;;
;; keyword value ... : 可选
;; :cwd — 工作目录。
;; :env — 环境变量覆盖。
;; :input — 写入子进程 stdin 的字符串。
;; :timeout — 超时时间（秒）。
;; :stdout — 'discard 或文件路径。
;; :stderr — 'stdout、'discard 或文件路径。
;; :stdin — 文件路径、'null、'guard 或 'inherit（均不可与 :input 同时使用）。
;; 'inherit 真直通宿主 stdin（#1816，用例见 run-stdin-inherit-test.scm）。
;;
;; 返回值
;; ----
;; integer
;; 退出码，0 表示成功。
;;
;; 说明
;; ----
;; 1. 字符串命令通过 wordexp 拆分后执行，不支持 shell 管道等特性。
;; 2. 列表形式以 symbol 开头，最终转换为字符串执行。
;; 3. :cwd 经 attr.curdir 在子进程内生效，不污染父进程目录；
;;    命令内含 cd 时不再报错（cd 也在子进程内切换，对外无副作用）。

(import (liii check)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (liii subprocess run)
  (scheme process-context)
) ;import

(when (or (os-linux?) (os-macos?))
  (check (zero? (run "true")) => #t)
  (check (zero? (run "false")) => #f)
  (check (run "echo hello") => 0)
  (check (zero? (run '(true))) => #t)
  (check (zero? (run '(false))) => #f)

  (let ((orig-dir (getcwd)))
    (run "pwd" :cwd "/tmp")
    (check (getcwd) => orig-dir)
  ) ;let

  (let ((orig-dir (getcwd)))
    (run '(pwd) :cwd "/tmp")
    (check (getcwd) => orig-dir)
  ) ;let

  ;; :cwd 与命令内 cd 可共存：二者都在子进程内生效，不污染父进程。
  ;; 复现见 issue #1818：cd 与 :cwd 冲突检查是不可靠的启发式，已取消。
  ;; 字符串命令经 wordexp 拆分，不支持 shell 连接符，用 sh -c 包装 cd。
  (let ((orig-dir (getcwd)))
    (check (run '(sh "-c" "cd /tmp") :cwd "/" :stdout 'discard) => 0)
    (check (getcwd) => orig-dir)
  ) ;let

  ;; :env
  (check (run '(sh "-c" "test $FOO = bar") :env '(("FOO" . "bar"))) => 0)

  ;; list form with symbol head
  (check (run '(printf "%s" "hello world")) => 0)

  ;; 回归（缺陷 3）：:stdin 'guard 与 :input 互斥，必须在 Scheme 层拒绝。
  (check-catch 'value-error (run "cat" :stdin 'guard :input "data"))
) ;when

(when (os-windows?)
  (check (zero? (run "python3 -c pass")) => #t)
  (check (zero? (run "python3 -c 1/0")) => #f)
  (check (run "python3 -c print('hello')") => 0)

  (let ((orig-dir (getcwd)))
    (run "python3 -c pass" :cwd (os-temp-dir))
    (check (getcwd) => orig-dir)
  ) ;let

  ;; :cwd 与命令内 cd 可共存（issue #1818）：二者都在子进程内生效，
  ;; 不污染父进程。Windows 的 cd 是 cmd 内建，用 cmd /c 包装执行。
  (let ((orig-dir (getcwd)))
    (check (run '(cmd "/c" "cd") :cwd (os-temp-dir) :stdout 'discard) => 0)
    (check (getcwd) => orig-dir)
  ) ;let

  ;; :env (need to preserve PATH on Windows)
  (let ((path-env (getenv "PATH")))
    (check
      (run "python3 -c pass" :env `(("FOO" . "bar") ("PATH" . ,path-env)))
      =>
      0
    ) ;check
  ) ;let

  ;; list form with symbol head
  (run-set! 'pyprint "python3")
  (check (run '(pyprint "-c" "print('hello world')")) => 0)

  ;; 回归（Windows inherit 颜色）：列表命令走 inherit 子进程路径时，
  ;; 子进程应共享父进程控制台，ANSI 颜色与行尾直通父 stdout 不被吞。
  ;; 修复前 CREATE_NO_WINDOW 使子进程脱离控制台、stdout 被吞。
  ;; 通过嵌套 gf 验证：内层 run 的 inherit 输出到达内层 gf stdout，
  ;; 被外层 capture 捕获到完整 ANSI 颜色序列。
  (let* ((esc (integer->char 27))
         (red-on (string esc #\[ #\3 #\1 #\m))
         (green-on (string esc #\[ #\3 #\2 #\m))
         (gf-path (car (command-line)))
         (inner-code (string-append "(import (liii subprocess))"
                       " (run '(\"python3\" \"-c\"" " \"import sys; e=chr(27);"
                       " sys.stdout.write(e+'[31mhello'+e+'[0m '+e+'[32mworld'+e+'[0m')\"))"
                     ) ;string-append
         ) ;inner-code
        ) ;
    (let-values (((out err code)
                  (%run-values (list gf-path "eval" inner-code) :stdout 'capture :stderr 'inherit)
                 ) ;
                ) ;
      (check code => 0)
      (check (string-contains? out red-on) => #t)
      (check (string-contains? out "hello") => #t)
      (check (string-contains? out green-on) => #t)
      (check (string-contains? out "world") => #t)
    ) ;let-values
  ) ;let*
) ;when

;; Windows：主进程立即退出、后台孙进程继续驻留 stdin 读端时，大 input
;; 会令写线程阻塞。run 必须取消阻塞写并及时收尾，不能卡在 join。
;; 嵌套 gf 为原始调用提供外层超时，避免回归时直接挂死整个测试 runner。
(when (os-windows?)
  (let* ((pid-file (string-append (os-temp-dir) "/gf-run-input-grandchild.pid"))
         (gf-path (car (command-line)))
         (inner-code
           (object->string
             `(begin
                (import (liii subprocess run))
                (run (list "python3"
                       "-c"
                       (string-append "import subprocess; p=subprocess.Popen(['python3','-c','import time; time.sleep(60)']);"
                         " f=open(r'"
                         ,pid-file
                         "','w'); f.write(str(p.pid)); f.close()"))
                  ,:input
                  (make-string 1000000 #\x)
                  ,:timeout
                  10
                  ,:stdout
                  'discard
                  ,:stderr
                  'discard))
           ) ;object->string
         ) ;inner-code
        ) ;
    (dynamic-wind
      (lambda ()
        (when (file-exists? pid-file)
          (run (list "taskkill" "/F" "/T" "/PID" (path-read-text pid-file))
            :stdin   'null
            :stdout  'discard
            :stderr  'discard
            :timeout 10
          ) ;run
          (delete-file pid-file)
        ) ;when
      ) ;lambda
      (lambda ()
        (let-values (((out err code)
                      (%run-values (list gf-path "eval" inner-code)
                        :stdin   'null
                        :stdout  'capture
                        :stderr  'capture
                        :timeout 20
                      ) ;%run-values
                     ) ;
                    ) ;
          (check err => "")
          (check (string-contains? out "0") => #t)
          (check code => 0)
          (check (file-exists? pid-file) => #t)
        ) ;let-values
      ) ;lambda
      (lambda ()
        ;; 驻留孙进程已脱离 run 的生命周期，断言失败也必须清理。
        (when (file-exists? pid-file)
          (run (list "taskkill" "/F" "/T" "/PID" (path-read-text pid-file))
            :stdin   'null
            :stdout  'discard
            :stderr  'discard
            :timeout 10
          ) ;run
          (delete-file pid-file)
        ) ;when
      ) ;lambda
    ) ;dynamic-wind
  ) ;let*
) ;when

;; 回归（#1815）：run 必须在派生前校验 :timeout，非数字报 type-error、
;; 非正数报 value-error，而非静默降级为“无超时”让调用方以为设了超时。
(check-catch 'type-error (run '(true) :timeout "abc"))
(check-catch 'type-error (run '(true) :timeout 'oops))
(check-catch 'value-error (run '(true) :timeout -5))
(check-catch 'value-error (run '(true) :timeout 0))

(check-report)
