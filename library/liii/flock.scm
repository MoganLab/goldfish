(define-library (liii flock)
  (export flock-file flock-release! take-process-lock)
  (import (scheme base)
    (scheme file)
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

    (define (%validate-path path)
      (unless (string? path)
        (type-error "flock-file: path must be a string")
      ) ;unless
    ) ;define

    (define* (flock-file path (timeout-ms 0))
      (%validate-path path)
      (%validate-timeout "flock-file" timeout-ms)
      (g_flock-file path timeout-ms)
    ) ;define*

    (define (flock-release! lock-handle)
      (unless (g_flock? lock-handle)
        (type-error "flock-release!: argument must be a lock handle")
      ) ;unless
      (g_flock-release! lock-handle)
    ) ;define

    (define (%lock-holder-pid lock-path)
      (and (file-exists? lock-path)
        (call-with-input-file lock-path
          (lambda (port)
            (let ((pid (catch #t (lambda () (read port)) (lambda args #f))))
              (and (exact-integer? pid) (> pid 0) pid)
            ) ;let
          ) ;lambda
        ) ;call-with-input-file
      ) ;and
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
      (g_flock-write-metadata lock
        (string-append (number->string (getpid))
          "\n"
          (g_flock-hostname)
          "\n"
          (number->string (current-second))
          "\n"
        ) ;string-append
      ) ;g_flock-write-metadata
    ) ;define

    (define (%valid-lock-name? name)
      (and (string? name)
        (not (string-null? name))
        (not (string-contains? name "/"))
        (not (string-contains? name "\\"))
      ) ;and
    ) ;define

    (define* (take-process-lock name data-dir (timeout-ms 0))
      (unless (%valid-lock-name? name)
        (type-error "take-process-lock: name must be a non-empty filename component")
      ) ;unless
      (unless (string? data-dir)
        (type-error "take-process-lock: data-dir must be a string")
      ) ;unless
      (let* ((lock-path (path->string (path-join data-dir (string-append name ".lock")))))
        (%validate-timeout "take-process-lock" timeout-ms)
        (let ((lock (flock-file lock-path timeout-ms)))
          (if lock
            (guard (condition (else (flock-release! lock) (raise condition)))
              (%lock-metadata-write lock)
              lock
            ) ;guard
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
