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

(import (liii check) (liii either) (liii os) (liii subprocess) (scheme file))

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

(let* ((condition-completed-path
         (string-append (os-temp-dir) (string (os-sep)) "gf-run-when-condition-completed")
       )
       (branch-ran-path
         (string-append (os-temp-dir) (string (os-sep)) "gf-run-when-branch-ran")
       )
       (quote-char (string (integer->char 34)))
       (timed-command
         (if (os-windows?)
           (list "cmd.exe" "/c"
             (string-append "ping -n 10 127.0.0.1 >NUL & echo completed>"
               quote-char condition-completed-path quote-char
             ) ;string-append
           ) ;list
           (list "sh" "-c"
             (string-append "sleep 10; printf completed > '" condition-completed-path "'")
           ) ;list
         ) ;if
       )
       (branch-command
         (if (os-windows?)
           (list "cmd.exe" "/c"
             (string-append "echo ran>" quote-char branch-ran-path quote-char)
           ) ;list
           (list "sh" "-c" (string-append "printf ran > '" branch-ran-path "'"))
         ) ;if
       )
      ) ;
  (when (file-exists? condition-completed-path)
    (delete-file condition-completed-path)
  ) ;when
  (when (file-exists? branch-ran-path)
    (delete-file branch-ran-path)
  ) ;when
  (check (either-right? (run-when timed-command branch-command :timeout 1)) => #t)
  (check (file-exists? condition-completed-path) => #f)
  (check (file-exists? branch-ran-path) => #t)
  (when (file-exists? condition-completed-path)
    (delete-file condition-completed-path)
  ) ;when
  (when (file-exists? branch-ran-path)
    (delete-file branch-ran-path)
  ) ;when
) ;let*

(check-report)
