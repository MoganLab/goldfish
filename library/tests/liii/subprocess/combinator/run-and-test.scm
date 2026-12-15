;; run-and
;; 顺序执行命令，失败即停（替代 shell 的 &&）。
;;
;; 语法
;; ----
;; (run-and command ...)
;; (run-and command ... keyword value ...)
;;
;; 参数
;; ----
;; command ... : 多个命令（字符串或列表）。
;;
;; keyword value ... : 可选
;; :cwd、:env、:timeout — 作用到每个命令。
;; :stdout、:stderr — 只对最后一个命令生效。
;; :input、:stdin — 只对第一个命令生效。
;;
;; 返回值
;; ----
;; Either
;; 全部成功时返回 Right（内含最后一个命令的退出码 0），
;; 失败时返回 Left（内含 <process-error> 记录）。

(import (liii check)
  (liii either)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (scheme file)
) ;import

(define pass-command (if (os-windows?) (list "cmd.exe" "/c" "exit 0") "true"))

(define fail-command (if (os-windows?) (list "cmd.exe" "/c" "exit 1") "false"))

(define all-options-env
  (append `(("PATH" . ,(getenv "PATH")))
    (if (os-windows?) `(("SystemRoot" . ,(getenv "SystemRoot"))) '())
    '(("GF_COMBINATOR_TEST" . "yes"))
  ) ;append
) ;define

(when (or (os-linux?) (os-macos?))
  (check (either-right? (run-and "true" "true")) => #t)
  (check (to-right (run-and "true" "true")) => 0)
  (let ((res (run-and "false" "true")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
  (let ((res (run-and "true" "false")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
  (check (either-right? (run-and "true" "true" :cwd "/tmp")) => #t)
  (check (to-right (run-and "true" "true" :cwd "/tmp")) => 0)
  (check
    (either-right? (run-and '(sh "-c" "test $FOO = bar") :env '(("FOO" . "bar"))))
    =>
    #t
  ) ;check
  (check
    (to-right (run-and '(sh "-c" "test $FOO = bar") :env '(("FOO" . "bar"))))
    =>
    0
  ) ;check

  ;; :stdout applies to every command
  (let ((tmpfile "/tmp/gf-run-and-stdout.txt"))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-and "echo a" "echo b" :stdout tmpfile)) => #t)
    (check (to-right (run-and "echo a" "echo b" :stdout tmpfile)) => 0)
    (check (path-read-text tmpfile) => "b\n")
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; :input only on first
  (check (either-right? (run-and "cat" "true" :input "hello")) => #t)
  (check (to-right (run-and "cat" "true" :input "hello")) => 0)

  ;; Multiple commands
  (check (either-right? (run-and "true" "true" "true")) => #t)
  (check (to-right (run-and "true" "true" "true")) => 0)
  (let ((res (run-and "true" "false" "true")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
) ;when

(when (os-windows?)
  (check (either-right? (run-and pass-command pass-command)) => #t)
  (check (to-right (run-and pass-command pass-command)) => 0)
  (let ((res (run-and fail-command pass-command)))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => fail-command)
    ) ;let
  ) ;let
  (let ((res (run-and pass-command fail-command)))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => fail-command)
    ) ;let
  ) ;let
  (check (either-right? (run-and pass-command pass-command :cwd (os-temp-dir)))
    =>
    #t
  ) ;check
  (check (to-right (run-and pass-command pass-command :cwd (os-temp-dir))) => 0)
  (let ((path-env (getenv "PATH")))
    (check
      (either-right?
        (run-and pass-command :env `(("FOO" . "bar") ("PATH" . ,path-env)))
      ) ;either-right?
      =>
      #t
    ) ;check
    (check
      (to-right
        (run-and pass-command :env `(("FOO" . "bar") ("PATH" . ,path-env)))
      ) ;to-right
      =>
      0
    ) ;check
  ) ;let

  ;; :stdout only on last
  (let ((tmpfile (string-append (os-temp-dir) "/gf-run-and-stdout-win.txt")))
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
    (check (either-right? (run-and pass-command pass-command :stdout tmpfile))
      =>
      #t
    ) ;check
    (check (to-right (run-and pass-command pass-command :stdout tmpfile)) => 0)
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; Multiple commands
  (check (either-right? (run-and pass-command pass-command pass-command)) => #t)
  (check (to-right (run-and pass-command pass-command pass-command)) => 0)
  (let ((res (run-and pass-command fail-command pass-command)))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => fail-command)
    ) ;let
  ) ;let
) ;when

;; 回归（#1815）：run-and 必须在派生前校验 :timeout，非数字报 type-error、
;; 非正数报 value-error，而非静默降级为“无超时”。
(check-catch 'type-error (run-and "true" "true" :timeout "abc"))
(check-catch 'value-error (run-and "true" "true" :timeout -5))
(check-catch 'value-error (run-and "true" "true" :timeout 0))
(check-catch 'value-error (run-and "true" :unknown 'value))
(check-catch 'value-error (run-and "true" :unknown))
(check-catch 'value-error (run-and "true" :cwd))
(check
  (either-right? (run-and (if (os-windows?)
                            (list "cmd.exe"
                              "/c"
                              "if %GF_COMBINATOR_TEST%==yes (exit /b 0) else (exit /b 1)"
                            ) ;list
                            '(sh "-c" "test $GF_COMBINATOR_TEST = yes")
                          ) ;if
                   :env all-options-env
                 ) ;run-and
  ) ;either-right?
  =>
  #t
) ;check
(let* ((expected-cwd (os-temp-dir))
       (resolved-cwd (path->string (path-realpath expected-cwd)))
       (cwd-output-path (string-append (os-temp-dir) (string (os-sep)) "gf-run-and-cwd-output")
       ) ;cwd-output-path
       (cwd-command (if (os-windows?) (list "cmd.exe" "/c" "cd") (list "pwd" "-P")))
      ) ;
  (when (file-exists? cwd-output-path)
    (delete-file cwd-output-path)
  ) ;when
  (let ((result (run-and cwd-command :cwd expected-cwd :stdout cwd-output-path)))
    (check (either-right? result) => #t)
    (check (file-exists? cwd-output-path) => #t)
    (when (file-exists? cwd-output-path)
      (check
        (string=?
          (path->string (path-realpath (string-trim-both (path-read-text cwd-output-path)))
          ) ;path->string
          resolved-cwd
        ) ;string=?
        =>
        #t
      ) ;check
      (delete-file cwd-output-path)
    ) ;when
  ) ;let
) ;let*
(check
  (either-right? (run-and (if (os-windows?)
                            (list "cmd.exe" "/c" "findstr /c:payload")
                            '(sh "-c" "grep -qx payload")
                          ) ;if
                   :input "payload"
                 ) ;run-and
  ) ;either-right?
  =>
  #t
) ;check
(check
  (either-left? (run-and (if (os-windows?) (list "cmd.exe" "/c" "findstr /r .") '(sh "-c"
                                                                                   "grep -q ."))
                  :stdin 'null
                ) ;run-and
  ) ;either-left?
  =>
  #t
) ;check
;; 超时必须远小于命令时长：Windows CI runner 负载高时进程启动开销可达秒级，
;; 0.2s 会在命令真正开始执行前到期，导致误判（main 上偶发同源 flake）。
(check
  (either-left? (run-and (if (os-windows?)
                           (list "cmd.exe" "/c" "ping -n 30 127.0.0.1 >NUL")
                           '(sh "-c" "sleep 30")
                         ) ;if
                  :timeout 5
                ) ;run-and
  ) ;either-left?
  =>
  #t
) ;check

(let* ((stdout-path (string-append (os-temp-dir) (string (os-sep)) "gf-run-and-stream-last-stdout")
       ) ;stdout-path
       (stderr-path (string-append (os-temp-dir) (string (os-sep)) "gf-run-and-stream-last-stderr")
       ) ;stderr-path
       (quote-char (string (integer->char 34)))
       (early-output (if (os-windows?)
                       (list "cmd.exe"
                         "/c"
                         (string-append "if exist " quote-char stdout-path
                           quote-char " exit /b 1 & if exist " quote-char
                           stderr-path quote-char
                           " exit /b 1 & echo early-stdout & echo early-stderr 1>&2"
                         ) ;string-append
                       ) ;list
                       (list "sh"
                         "-c"
                         (string-append "test ! -e '" stdout-path
                           "' && test ! -e '" stderr-path
                           "' && printf 'early-stdout\\n' && printf 'early-stderr\\n' >&2"
                         ) ;string-append
                       ) ;list
                     ) ;if
       ) ;early-output
       (write-last (if (os-windows?)
                     (list "cmd.exe" "/c" "echo last-stdout & echo last-stderr 1>&2")
                     '(sh "-c"
                        "printf 'last-stdout\\n'; printf 'last-stderr\\n' >&2")
                   ) ;if
       ) ;write-last
      ) ;
  (when (file-exists? stdout-path)
    (delete-file stdout-path)
  ) ;when
  (when (file-exists? stderr-path)
    (delete-file stderr-path)
  ) ;when
  (check (either-right? (run-and early-output write-last :stdout stdout-path :stderr stderr-path)
         ) ;either-right?
    =>
    #t
  ) ;check
  (check (string-trim-both (path-read-text stdout-path)) => "last-stdout")
  (check (string-trim-both (path-read-text stderr-path)) => "last-stderr")
  (delete-file stdout-path)
  (delete-file stderr-path)
) ;let*

(check-report)
