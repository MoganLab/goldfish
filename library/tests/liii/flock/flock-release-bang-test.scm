;; flock-release!
;; Releases an exclusive file lock; repeated release calls are safe.
;;
;; 语法
;; ----
;; (flock-release! lock-handle)
;;
;; 参数
;; ----
;; lock-handle : lock handle returned by flock-file or take-process-lock.
;;
;; 返回值
;; ----
;; Unspecified.

(import (liii check) (liii flock) (liii path) (liii tempfile))

(check-set-mode! 'report-failed)

(with-temp-dir
  (lambda (dir)
    (let* ((path (path->string (path-join dir "lock"))) (lock (flock-file path)))
      (flock-release! lock)
      (flock-release! lock)
      (let ((next-lock (flock-file path)))
        (check (not (not next-lock)) => #t)
        (flock-release! next-lock)
      ) ;let
    ) ;let*
  ) ;lambda
  "goldfish-flock-release-test-"
) ;with-temp-dir

(check-catch 'type-error (flock-release! #f))

(check-report)
