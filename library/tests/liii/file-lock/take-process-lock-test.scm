;; take-process-lock
;; Locks one named file within a data directory and records holder diagnostics.
;;
;; 语法
;; ----
;; (take-process-lock name data-dir [timeout-ms])
;;
;; 参数
;; ----
;; name : string? lock name; data-dir : string? lock directory.
;;
;; 返回值
;; ----
;; lock handle; raises file-lock-timeout when held beyond the timeout.

(import (liii check)
  (liii file-lock)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (liii tempfile)
  (scheme process-context)
  (scheme time)
) ;import

(check-set-mode! 'report-failed)

(define (scheme-string value)
  (let ((port (open-output-string)))
    (write value port)
    (get-output-string port)
  ) ;let
) ;define

(define (lock-code data-dir action)
  (if (eq? action 'hold)
    (string-append "(import (liii file-lock) (liii time)) "
      "(let ((lock (take-process-lock \"server\" "
      (scheme-string data-dir)
      "))) (display \"ready\") (newline) (flush-output-port) (sleep 60))"
    ) ;string-append
    (string-append "(import (liii file-lock)) "
      "(let ((lock (file-lock-acquire "
      (scheme-string (path->string (path-join data-dir "server.lock")))
      "))) (if lock (begin (display \"locked\") (newline) (file-lock-release! lock)) "
      "(begin (display \"busy\") (newline))))"
    ) ;string-append
  ) ;if
) ;define

(define (timeout-code data-dir timeout-ms)
  (string-append "(import (liii error) (liii file-lock)) "
    "(catch #t "
    "(lambda () (take-process-lock \"server\" "
    (scheme-string data-dir)
    " "
    (number->string timeout-ms)
    ") (display \"unexpected-success\")) "
    "(lambda (tag . info) (display (catch-error->string tag info))))"
  ) ;string-append
) ;define

(define (goldfish-command)
  (car (command-line))
) ;define

(define (start-holder data-dir)
  (let ((proc (process-spawn (list (goldfish-command) "eval" (lock-code data-dir 'hold))
                :stdout 'pipe
                :stderr 'pipe
              ) ;process-spawn
        ) ;proc
       ) ;
    (check (process-read-line proc :stream 'stdout) => "ready")
    proc
  ) ;let
) ;define

(define (run-attempt data-dir)
  (let ((proc (process-spawn (list (goldfish-command) "eval" (lock-code data-dir 'attempt))
                :stdout 'pipe
                :stderr 'pipe
              ) ;process-spawn
        ) ;proc
       ) ;
    (let ((result (process-read-line proc :stream 'stdout)))
      (check (process-wait proc 5000) => 0)
      (process-close proc)
      result
    ) ;let
  ) ;let
) ;define

(define (run-timeout-attempt data-dir timeout-ms)
  (let ((proc (process-spawn (list (goldfish-command) "eval" (timeout-code data-dir timeout-ms))
                :stdout 'pipe
                :stderr 'pipe
              ) ;process-spawn
        ) ;proc
       ) ;
    (let ((result (process-read-line proc :stream 'stdout)))
      (check (process-wait proc 5000) => 0)
      (process-close proc)
      result
    ) ;let
  ) ;let
) ;define

(with-temp-dir
  (lambda (data-dir)
    (let* ((lock-path (path->string (path-join data-dir "direct.lock")))
           (lock (file-lock-acquire lock-path))
          ) ;
      (check (not (not lock)) => #t)
      (check-false (file-lock-acquire lock-path))
      (file-lock-release! lock)
      (file-lock-release! lock)
      (let ((again (file-lock-acquire lock-path)))
        (check (not (not again)) => #t)
        (file-lock-release! again)
      ) ;let
    ) ;let*

    (let* ((lock (take-process-lock "server" data-dir))
           (lock-path (path-join data-dir "server.lock"))
           (metadata-lines (string-split (g_file_lock_read_metadata (path->string lock-path)) #\newline)
           ) ;metadata-lines
          ) ;
      (check-false (file-lock-acquire (path->string lock-path) 10))
      (check (car metadata-lines) => (number->string (getpid)))
      (check-true (not (string-null? (cadr metadata-lines))))
      (check-true (not (string-null? (caddr metadata-lines))))
      (check (run-attempt data-dir) => "busy")
      (file-lock-release! lock)
      (check (run-attempt data-dir) => "locked")
    ) ;let*

    (let* ((lock (take-process-lock "服务" data-dir))
           (lock-path (path-join data-dir "服务.lock"))
           (metadata (g_file_lock_read_metadata (path->string lock-path)))
          ) ;
      (check-true (path-file? lock-path))
      (check (car (string-split metadata #\newline)) => (number->string (getpid)))
      (file-lock-release! lock)
    ) ;let*

    (let* ((holder (start-holder data-dir)))
      (check (run-attempt data-dir) => "busy")
      (check-true (string-contains? (run-timeout-attempt data-dir 20)
                    (number->string (process-pid holder))
                  ) ;string-contains?
      ) ;check-true
      (process-kill holder)
      (process-wait holder 5000)
      (process-close holder)
      (check (run-attempt data-dir) => "locked")
    ) ;let*

    ;; An embedded NUL must never truncate the lock path before ".lock".
    (let* ((victim (path->string (path-join data-dir "victim")))
           (link-path (path->string (path-join data-dir "nul.lock")))
          ) ;
      (path-write-text (path victim) "victim-content")
      (check-catch 'type-error
        (take-process-lock (string-append "victim" (string (integer->char 0))) data-dir)
      ) ;check-catch
      (check-catch 'type-error
        (take-process-lock (string-append "nul" (string (integer->char 0))) data-dir)
      ) ;check-catch
      (check (path-read-text (path victim)) => "victim-content")
      (check-false (file-exists? link-path))
      (check-false (file-exists? (path->string (path-join data-dir "nul"))))
    ) ;let*

    ;; A symlink at <name>.lock must not redirect truncation to its target.
    (unless (os-windows?)
      (let* ((target (path->string (path-join data-dir "target.txt")))
             (link-path (path->string (path-join data-dir "sym.lock")))
            ) ;
        (path-write-text (path target) "sentinel-data")
        (run (list "ln" "-s" target link-path) :timeout 5000)
        (check-catch 'os-error (take-process-lock "sym" data-dir))
        (check-catch 'os-error (file-lock-acquire link-path))
        (check (path-read-text (path target)) => "sentinel-data")
      ) ;let*
    ) ;unless
  ) ;lambda
  "goldfish-file-lock-test-"
) ;with-temp-dir

;; 32768 UTF-8 bytes fit in the Windows buffer as UTF-16, but not as a single filename.
(let ((path (string-append (make-string 32765 #\a) "锁")))
  (check-catch 'os-error (file-lock-acquire path))
  (check-false (g_file_lock_read_metadata path))
) ;let

(when (os-windows?)
  ;; 32768 UTF-16 units leave no room for the terminator, so conversion must fail.
  (let ((path (make-string 32768 #\a)))
    (check-catch 'os-error (file-lock-acquire path))
    (check-catch 'os-error (g_file_lock_read_metadata path))
  ) ;let
) ;when

(check-catch 'type-error (file-lock-acquire 42))
(check-catch 'type-error (file-lock-acquire "x" "bad"))
(check-catch 'value-error (file-lock-acquire "x" -1))
(check-catch 'type-error (file-lock-release! #f))
(check-catch 'type-error (take-process-lock 42 "dir"))
(check-catch 'type-error (take-process-lock "a/b" "dir"))
(check-catch 'type-error (take-process-lock "D:server" "dir"))
(check-catch 'type-error (take-process-lock "C:" "dir"))
(check-catch 'type-error
  (take-process-lock (string-append "a" (string (integer->char 0)) "b") "dir"))
(check-catch 'value-error (take-process-lock "server" "dir" -1))

(check-report)
