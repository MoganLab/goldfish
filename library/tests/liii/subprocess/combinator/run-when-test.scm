;; run-when
;; 条件不满足时执行命令。
;;
;; 语法
;; ----
;; (run-when condition-command command)
;; (run-when condition-command command keyword value ...)
;;
;; 参数
;; ----
;; condition-command : string 或 list
;; 返回非 0 时执行 command。
;;
;; command : string 或 list
;;
;; keyword value ... : 可选
;; :cwd、:env、:timeout、:stdout、:stderr — 作用到条件和执行的命令。
;; :input、:stdin — 只对条件命令生效。
;; 条件命令默认超时 30 秒；显式 :timeout 作用到条件和执行命令。
;;
;; 返回值
;; ----
;; Either
;; condition 满足时返回 Right 0；command 成功时返回 Right 0，
;; 失败时返回 Left（内含 <process-error> 记录）。

(import (liii check) (liii either) (liii os) (liii subprocess))

(define pass-command (if (os-windows?) "python3 -c pass" "true"))

(define fail-command (if (os-windows?) "python3 -c 1/0" "false"))

(define slow-command
  (if (os-windows?)
    (list "ping" "-n" "10" "127.0.0.1")
    (list "sleep" "10")
  ) ;if
) ;define

(define all-options-env
  `(("PATH" . ,(getenv "PATH")) ("GF_COMBINATOR_TEST" . "yes"))
) ;define

(when (or (os-linux?) (os-macos?))
  (check (either-right? (run-when "false" "echo yes")) => #t)
  (check (to-right (run-when "false" "echo yes")) => 0)
  (check (either-right? (run-when "true" "echo yes")) => #t)
  (check (to-right (run-when "true" "echo yes")) => 0)

  (let ((res (run-when "false" "false")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "false")
    ) ;let
  ) ;let
) ;when

(when (os-windows?)
  (check (either-right? (run-when "python3 -c 1/0" "python3 -c pass")) => #t)
  (check (to-right (run-when "python3 -c 1/0" "python3 -c pass")) => 0)
  (check (either-right? (run-when "python3 -c pass" "python3 -c pass")) => #t)
  (check (to-right (run-when "python3 -c pass" "python3 -c pass")) => 0)

  (let ((res (run-when "python3 -c 1/0" "python3 -c 1/0")))
    (check (either-left? res) => #t)
    (let ((err (to-left res)))
      (check (process-error? err) => #t)
      (check (process-error-code err) => 1)
      (check (process-error-command err) => "python3 -c 1/0")
    ) ;let
  ) ;let
) ;when

(check-catch 'value-error (run-when "true" "false" :unknown 'value))
(check-catch 'value-error (run-when "true" "false" :unknown))
(check-catch 'value-error (run-when "true" "false" :cwd))
(check (either-right? (run-when fail-command
                        pass-command
                        :cwd     (os-temp-dir)
                        :env     all-options-env
                        :timeout 5
                        :input   "input"
                        :stdout  'discard
                        :stderr  'discard
                      ) ;run-when
       ) ;either-right?
  =>
  #t
) ;check
(check (either-right? (run-when pass-command pass-command :stdin 'null)) => #t)
(check (either-right? (run-when slow-command pass-command)) => #t)
(check (either-left? (run-when slow-command fail-command :timeout 1)) => #t)
(check (either-left? (run-when fail-command slow-command :timeout 1)) => #t)

(define run-when-timeout-branch-ran? #f)

(run-set! 'mark-run-when-timeout-branch
  (lambda () (set! run-when-timeout-branch-ran? #t))
) ;run-set!

(check
  (either-right?
    (run-when slow-command '(mark-run-when-timeout-branch) :timeout 1)
  ) ;either-right?
  =>
  #t
) ;check
(check run-when-timeout-branch-ran? => #t)

(check-report)
