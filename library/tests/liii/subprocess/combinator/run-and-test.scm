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
;; :cwd、:env、:timeout、:stdout、:stderr — 作用到每个命令。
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
  (liii subprocess)
  (scheme file)
) ;import

(define pass-command (if (os-windows?) "python3 -c pass" "true"))

(define all-options-env
  `(("PATH" . ,(getenv "PATH")) ("GF_COMBINATOR_TEST" . "yes"))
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
  (check (either-right? (run-and "python3 -c pass" "python3 -c pass")) => #t)
  (check (to-right (run-and "python3 -c pass" "python3 -c pass")) => 0)
  (let ((res (run-and "python3 -c 1/0" "python3 -c pass")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
  (let ((res (run-and "python3 -c pass" "python3 -c 1/0")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
  (check (either-right? (run-and "python3 -c pass" "python3 -c pass" :cwd (os-temp-dir)))
    =>
    #t
  ) ;check
  (check (to-right (run-and "python3 -c pass" "python3 -c pass" :cwd (os-temp-dir)))
    =>
    0
  ) ;check
  (let ((path-env (getenv "PATH")))
    (check
      (either-right?
        (run-and "python3 -c pass" :env `(("FOO" . "bar") ("PATH" . ,path-env)))
      ) ;either-right?
      =>
      #t
    ) ;check
    (check
      (to-right
        (run-and "python3 -c pass" :env `(("FOO" . "bar") ("PATH" . ,path-env)))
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
    (check (either-right? (run-and "python3 -c pass" "python3 -c pass" :stdout tmpfile))
      =>
      #t
    ) ;check
    (check (to-right (run-and "python3 -c pass" "python3 -c pass" :stdout tmpfile))
      =>
      0
    ) ;check
    (when (file-exists? tmpfile)
      (delete-file tmpfile)
    ) ;when
  ) ;let

  ;; Multiple commands
  (check (either-right? (run-and "python3 -c pass" "python3 -c pass" "python3 -c pass"))
    =>
    #t
  ) ;check
  (check (to-right (run-and "python3 -c pass" "python3 -c pass" "python3 -c pass"))
    =>
    0
  ) ;check
  (let ((res (run-and "python3 -c pass" "python3 -c 1/0" "python3 -c pass")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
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
(check (either-right? (run-and pass-command
                        pass-command
                        :cwd     (os-temp-dir)
                        :env     all-options-env
                        :timeout 5
                        :input   "input"
                        :stdout  'discard
                        :stderr  'discard
                      ) ;run-and
       ) ;either-right?
  =>
  #t
) ;check
(check (either-right? (run-and pass-command :stdin 'null)) => #t)

(check-report)
