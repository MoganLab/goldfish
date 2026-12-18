;; flock-file
;; Acquires an exclusive inter-process lock on a file.
;;
;; 语法
;; ----
;; (flock-file path [timeout-ms])
;;
;; 参数
;; ----
;; path : string? lock-file path; timeout-ms : non-negative exact integer.
;;
;; 返回值
;; ----
;; Lock handle on success, or #f when another process holds the lock.

(import (liii check) (liii flock) (liii path) (liii tempfile))

(check-set-mode! 'report-failed)

(with-temp-dir
  (lambda (dir)
    (let* ((path (path->string (path-join dir "lock"))) (lock (flock-file path)))
      (check (not (not lock)) => #t)
      (check-false (flock-file path))
      (check-false (flock-file path 10))
      (flock-release! lock)
      (let ((next-lock (flock-file path)))
        (check (not (not next-lock)) => #t)
        (flock-release! next-lock)
      ) ;let
    ) ;let*
  ) ;lambda
  "goldfish-flock-file-test-"
) ;with-temp-dir

(check-catch 'type-error (flock-file 42))
(check-catch 'type-error (flock-file "x" "bad"))
(check-catch 'value-error (flock-file "x" -1))

(check-report)
