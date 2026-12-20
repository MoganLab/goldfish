;; file-lock-release!
;; Releases an exclusive file lock; repeated release calls are safe.
;;
;; 语法
;; ----
;; (file-lock-release! lock-handle)
;;
;; 参数
;; ----
;; lock-handle : lock handle returned by file-lock-acquire or take-process-lock.
;;
;; 返回值
;; ----
;; Unspecified.

(import (liii check) (liii file-lock) (liii path) (liii tempfile))

(check-set-mode! 'report-failed)

(with-temp-dir
  (lambda (dir)
    (let* ((path (path->string (path-join dir "lock"))) (lock (file-lock-acquire path)))
      (file-lock-release! lock)
      (file-lock-release! lock)
      (let ((next-lock (file-lock-acquire path)))
        (check (not (not next-lock)) => #t)
        (file-lock-release! next-lock)
      ) ;let
    ) ;let*
  ) ;lambda
  "goldfish-file-lock-release-test-"
) ;with-temp-dir

(check-catch 'type-error (file-lock-release! #f))

(check-report)
