;; run-if
;; 条件执行命令（替代 shell 的 if test）。
;;
;; 语法
;; ----
;; (run-if condition-command then-command else-command)
;; (run-if condition-command then-command else-command keyword value ...)
;;
;; 参数
;; ----
;; condition-command : string 或 list
;; 返回 0 时执行 then-command，否则执行 else-command。
;;
;; then-command、else-command : string 或 list
;;
;; keyword value ... : 可选
;; :cwd、:env、:timeout、:stdout、:stderr — 作用到条件和执行的分支命令。
;; :input、:stdin — 只对条件命令生效。
;; 条件命令默认超时 30 秒；显式 :timeout 作用到条件和分支命令。
;;
;; 返回值
;; ----
;; Either
;; 被执行命令成功时返回 Right（内含退出码 0），失败时返回 Left（内含 <process-error> 记录）。

(import (liii check) (liii either) (liii os) (liii subprocess))

(define pass-command (if (os-windows?) "python3 -c pass" "true"))

(define fail-command (if (os-windows?) "python3 -c 1/0" "false"))

(define slow-command
  (if (os-windows?)
    (list "cmd.exe" "/c" "ping -n 10 127.0.0.1 >NUL")
    '(sh "-c" "sleep 10")
  ) ;if
) ;define

(define timeout-pass-command
  (if (os-windows?) (list "cmd.exe" "/c" "exit 0") "true")
) ;define

(define timeout-fail-command
  (if (os-windows?) (list "cmd.exe" "/c" "exit 1") "false")
) ;define

(define all-options-env
  `(("PATH" . ,(getenv "PATH")) ("GF_COMBINATOR_TEST" . "yes"))
) ;define

(when (or (os-linux?) (os-macos?))
  (check (either-right? (run-if "false" "echo yes" "echo no")) => #t)
  (check (to-right (run-if "false" "echo yes" "echo no")) => 0)

  (let ((res (run-if "true" "false" "echo no")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
  (let ((res (run-if "false" "echo yes" "false")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
) ;when

(when (os-windows?)
  (check (either-right? (run-if "python3 -c 1/0" "python3 -c pass" "python3 -c pass"))
    =>
    #t
  ) ;check
  (check (to-right (run-if "python3 -c 1/0" "python3 -c pass" "python3 -c pass"))
    =>
    0
  ) ;check

  (let ((res (run-if "python3 -c pass" "python3 -c 1/0" "python3 -c pass")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
  (let ((res (run-if "python3 -c 1/0" "python3 -c pass" "python3 -c 1/0")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
) ;when

(check-catch 'value-error (run-if "true" "true" "false" :unknown 'value))
(check-catch 'value-error (run-if "true" "true" "false" :unknown))
(check-catch 'value-error (run-if "true" "true" "false" :cwd))
(check (either-right? (run-if pass-command
                        pass-command
                        fail-command
                        :cwd     (os-temp-dir)
                        :env     all-options-env
                        :timeout 5
                        :input   "input"
                        :stdout  'discard
                        :stderr  'discard
                      ) ;run-if
       ) ;either-right?
  =>
  #t
) ;check
(check (either-right? (run-if pass-command pass-command fail-command :stdin 'null))
  =>
  #t
) ;check
(check (either-right? (run-if slow-command pass-command fail-command)) => #t)
(check (either-left? (run-if slow-command pass-command fail-command :timeout 1))
  =>
  #t
) ;check
(check (either-left? (run-if pass-command slow-command fail-command :timeout 1))
  =>
  #t
) ;check
(check
  (either-right?
    (run-if slow-command timeout-fail-command timeout-pass-command :timeout 1)
  ) ;either-right?
  =>
  #t
) ;check

(check-report)
