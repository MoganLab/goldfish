;; file-lock-acquire
;; Acquires an exclusive inter-process lock on a file.
;;
;; 语法
;; ----
;; (file-lock-acquire path [timeout-ms])
;;
;; 参数
;; ----
;; path : string? lock-file path; timeout-ms : non-negative exact integer.
;;
;; 返回值
;; ----
;; Lock handle on success, or #f when another process holds the lock.

(import (liii check) (liii file-lock) (liii go) (liii path) (liii tempfile))

(check-set-mode! 'report-failed)

(define (file-lock-worker ch path)
  (let ((lock (file-lock-acquire path)))
    (if lock
      (begin
        (file-lock-release! lock)
        (chan-send! ch #t)
      ) ;begin
      (chan-send! ch #f)
    ) ;if
  ) ;let
) ;define

(with-temp-dir
  (lambda (dir)
    (let* ((path (path->string (path-join dir "lock"))) (lock (file-lock-acquire path)))
      (check (not (not lock)) => #t)
      (check-false (file-lock-acquire path))
      (check-false (file-lock-acquire path 10))
      (file-lock-release! lock)
      (let ((next-lock (file-lock-acquire path)))
        (check (not (not next-lock)) => #t)
        (file-lock-release! next-lock)
      ) ;let
      (let ((ch (make-chan 1)))
        (go (file-lock-worker ch path))
        (check (chan-recv! ch 5000 #f) => #t)
      ) ;let
    ) ;let*
  ) ;lambda
  "goldfish-file-lock-acquire-test-"
) ;with-temp-dir

(check-catch 'type-error (file-lock-acquire 42))
(check-catch 'type-error (file-lock-acquire "x" "bad"))
(check-catch 'value-error (file-lock-acquire "x" -1))
(check-catch 'value-error
  (file-lock-acquire (string-append "x" (string (integer->char 0)) ".lock")))

(check-report)
