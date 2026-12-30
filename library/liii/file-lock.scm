(define-library (liii file-lock)
  (export file-lock-acquire file-lock-release! take-process-lock)
  (import (scheme base)
    (scheme time)
    (liii base)
    (liii error)
    (liii os)
    (liii path)
    (liii string)
    (liii time)
  ) ;import
  (begin

    (define (%validate-timeout caller timeout-ms)
      (unless (exact-integer? timeout-ms)
        (type-error (string-append caller ": timeout-ms must be an exact integer"))
      ) ;unless
      (unless (>= timeout-ms 0)
        (value-error (string-append caller ": timeout-ms must be a non-negative exact integer")
        ) ;value-error
      ) ;unless
    ) ;define

    (define %nul-char (integer->char 0))

    (define (%validate-path path)
      (unless (string? path)
        (type-error "file-lock-acquire: path must be a string")
      ) ;unless
      (when (string-index path %nul-char)
        (value-error "file-lock-acquire: path must not contain NUL bytes")
      ) ;when
    ) ;define

    (define* (file-lock-acquire path (timeout-ms 0))
      (%validate-path path)
      (%validate-timeout "file-lock-acquire" timeout-ms)
      (g_file_lock_acquire path timeout-ms)
    ) ;define*

    (define (file-lock-release! lock-handle)
      (unless (g_file_lock? lock-handle)
        (type-error "file-lock-release!: argument must be a lock handle")
      ) ;unless
      (g_file_lock_release! lock-handle)
    ) ;define

    (define (%lock-holder-pid lock-path)
      (let ((metadata (g_file_lock_read_metadata lock-path)))
        (and (string? metadata)
          (let ((pid
                  (catch #t (lambda () (read (open-input-string metadata))) (lambda args #f))
                ) ;pid
               ) ;
            (and (exact-integer? pid) (> pid 0) pid)
          ) ;let
        ) ;and
      ) ;let
    ) ;define

    (define (%lock-holder-pid-after-wait lock-path)
      (let loop
        ((attempts 10))
        (let ((pid (%lock-holder-pid lock-path)))
          (if (or pid (= attempts 0)) pid (begin (sleep 0.01) (loop (- attempts 1))))
        ) ;let
      ) ;let
    ) ;define

    (define (%lock-metadata-write lock)
      (g_file_lock_write-metadata lock
        (string-append (number->string (getpid))
          "\n"
          (g_file_lock_hostname)
          "\n"
          (number->string (current-second))
          "\n"
        ) ;string-append
      ) ;g_file_lock_write-metadata
    ) ;define

    (define (%valid-lock-name? name)
      (if (not (string? name))
        (values #f "name must be a string")
        (cond ((string-null? name) (values #f "name must not be empty"))
              ((string-contains? name "/") (values #f "name must not contain '/'"))
              ((string-contains? name "\\") (values #f "name must not contain '\\\\'"))
              ((and (os-windows?) (string-contains? name ":"))
               (values #f "name must not contain ':' on Windows")
              ) ;
              ((string-index name %nul-char) (values #f "name must not contain NUL bytes"))
              (else (values #t #f))
        ) ;cond
      ) ;if
    ) ;define

    (define* (take-process-lock name data-dir (timeout-ms 0))
      (let-values (((ok reason) (%valid-lock-name? name)))
        (unless ok
          (if (string? name)
            (value-error (string-append "take-process-lock: " reason))
            (type-error "take-process-lock: name must be a string")
          ) ;if
        ) ;unless
      ) ;let-values
      (unless (string? data-dir)
        (type-error "take-process-lock: data-dir must be a string")
      ) ;unless
      (let* ((lock-path (path->string (path-join data-dir (string-append name ".lock")))))
        (%validate-timeout "take-process-lock" timeout-ms)
        (let ((lock (file-lock-acquire lock-path timeout-ms)))
          (if lock
            (catch #t
              (lambda () (%lock-metadata-write lock) lock)
              (lambda (tag . info) (file-lock-release! lock) (apply error (cons tag info)))
            ) ;catch
            (let ((pid (%lock-holder-pid-after-wait lock-path)))
              (error 'file-lock-timeout
                (string-append "take-process-lock: timed out waiting for "
                  lock-path
                  "; holder pid: "
                  (if pid (number->string pid) "unavailable")
                ) ;string-append
              ) ;error
            ) ;let
          ) ;if
        ) ;let
      ) ;let*
    ) ;define*

  ) ;begin
) ;define-library
