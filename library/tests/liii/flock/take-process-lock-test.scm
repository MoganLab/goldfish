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
  (liii error)
  (liii flock)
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
    (string-append "(import (liii flock) (liii time)) "
      "(let ((lock (take-process-lock \"server\" "
      (scheme-string data-dir)
      "))) (display \"ready\") (newline) (flush-output-port) (sleep 60))"
    ) ;string-append
    (string-append "(import (liii flock)) "
      "(let ((lock (flock-file "
      (scheme-string (path->string (path-join data-dir "server.lock")))
      "))) (if lock (begin (display \"locked\") (newline) (flock-release! lock)) "
      "(begin (display \"busy\") (newline))))"
    ) ;string-append
  ) ;if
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

(define (capture-error proc)
  (catch #t
    (lambda () (proc) #f)
    (lambda (tag . info) (catch-error->string tag info))
  ) ;catch
) ;define

(with-temp-dir
  (lambda (data-dir)
    (let* ((lock-path (path->string (path-join data-dir "direct.lock")))
           (lock (flock-file lock-path))
          ) ;
      (check (not (not lock)) => #t)
      (check-false (flock-file lock-path))
      (flock-release! lock)
      (flock-release! lock)
      (let ((again (flock-file lock-path)))
        (check (not (not again)) => #t)
        (flock-release! again)
      ) ;let
    ) ;let*

    (let* ((lock (take-process-lock "server" data-dir))
           (lock-path (path-join data-dir "server.lock"))
           (metadata-lines (string-split (path-read-text lock-path) #\newline))
          ) ;
      (check-false (flock-file (path->string lock-path) 10))
      (check (car metadata-lines) => (number->string (getpid)))
      (check-true (not (string-null? (cadr metadata-lines))))
      (check-true (not (string-null? (caddr metadata-lines))))
      (check (run-attempt data-dir) => "busy")
      (let ((error-text (capture-error (lambda () (take-process-lock "server" data-dir 20)))
            ) ;error-text
           ) ;
        (check-true (string-contains? error-text (number->string (getpid))))
      ) ;let
      (flock-release! lock)
      (check (run-attempt data-dir) => "locked")
    ) ;let*

    (let* ((holder (start-holder data-dir)))
      (process-kill holder)
      (process-wait holder 5000)
      (process-close holder)
      (check (run-attempt data-dir) => "locked")
    ) ;let*
  ) ;lambda
  "goldfish-flock-test-"
) ;with-temp-dir

(check-catch 'type-error (flock-file 42))
(check-catch 'type-error (flock-file "x" "bad"))
(check-catch 'value-error (flock-file "x" -1))
(check-catch 'type-error (flock-release! #f))
(check-catch 'type-error (take-process-lock 42 "dir"))
(check-catch 'type-error (take-process-lock "a/b" "dir"))
(check-catch 'value-error (take-process-lock "server" "dir" -1))

(check-report)
