(define-library (liii os)
  (export os-arch os-type os-windows? os-linux? os-macos? os-temp-dir os-sep
    pathsep os-call mkdir chdir rmdir os-remove rename getenv putenv unsetenv
    getcwd listdir access getlogin getpid isdir os-tty? console-kbhit?
    console-getch console-raw-mode! console-raw-mode-state os-terminal-size
    urandom
  ) ;export
  (import (scheme base)
    (scheme process-context)
    (liii base)
    (liii error)
    (liii string)
  ) ;import
  (begin

    (define (os-arch)
      (g_os-arch)
    ) ;define

    (define (os-type)
      (g_os-type)
    ) ;define

    (define (os-linux?)
      (let ((name (os-type)))
        (and name (string=? name "Linux"))
      ) ;let
    ) ;define

    (define (os-macos?)
      (let ((name (os-type)))
        (and name (string=? name "Darwin"))
      ) ;let
    ) ;define

    (define (os-windows?)
      (let ((name (os-type)))
        (and name (string=? name "Windows"))
      ) ;let
    ) ;define

    (define (os-sep)
      (if (os-windows?) #\\ #\/)
    ) ;define

    (define (pathsep)
      (if (os-windows?) #\; #\:)
    ) ;define

    (define isdir g_isdir)

    (define (%check-dir-andthen path f)
      (cond ((not (file-exists? path))
             (file-not-found-error (string-append "No such file or directory: '" path "'"))
            ) ;
            ((not (g_isdir path))
             (not-a-directory-error (string-append "Not a directory: '" path "'"))
            ) ;
            (else (f path))
      ) ;cond
    ) ;define

    (define (os-call command)
      (g_os-call command)
    ) ;define

    (define (system command)
      (g_system command)
    ) ;define

    (define (access path mode)
      (cond ((eq? mode 'F_OK) (g_access path 0))
            ((eq? mode 'X_OK) (g_access path 128))
            ((eq? mode 'W_OK) (g_access path 2))
            ((eq? mode 'R_OK) (g_access path 1))
            (else (value-error "Allowed mode 'F_OK, 'X_OK,'W_OK, 'R_OK"))
      ) ;cond
    ) ;define

    (define* (getenv key (default #f))
      (let ((val (get-environment-variable key)))
        (if val val default)
      ) ;let
    ) ;define*

    (define (putenv key value)
      (if (and (string? key) (string? value))
        (g_setenv key value)
        (type-error "(putenv key value): key and value must be strings")
      ) ;if
    ) ;define

    (define (unsetenv key)
      (g_unsetenv key)
    ) ;define

    (define (os-temp-dir)
      (let ((temp-dir (g_os-temp-dir)))
        (string-remove-suffix temp-dir (string (os-sep)))
      ) ;let
    ) ;define

    (define (mkdir path)
      (if (file-exists? path)
        (file-exists-error (string-append "File exists: '" path "'"))
        (g_mkdir path)
      ) ;if
    ) ;define

    (define (rmdir path)
      (%check-dir-andthen path g_rmdir)
    ) ;define

    (define (os-remove path)
      (cond ((not (string? path)) (type-error "(os-remove path): path must be string"))
            ((not (file-exists? path))
             (file-not-found-error (string-append "File not found: " path))
            ) ;
            ((g_isdir path) (value-error "Cannot remove a directory (use 'rmdir' instead)"))
            (else (g_remove-file path))
      ) ;cond
    ) ;define

    (define (rename src dst)
      (cond ((not (string? src)) (type-error "(rename src dst): src must be string"))
            ((not (string? dst)) (type-error "(rename src dst): dst must be string"))
            ((not (file-exists? src))
             (file-not-found-error (string-append "File not found: " src))
            ) ;
            ((file-exists? dst) (file-exists-error (string-append "File exists: " dst)))
            (else (g_rename src dst))
      ) ;cond
    ) ;define

    (define (chdir path)
      (if (file-exists? path)
        (g_chdir path)
        (file-not-found-error (string-append "No such file or directory: '" path "'"))
      ) ;if
    ) ;define

    (define (listdir path)
      (%check-dir-andthen path g_listdir)
    ) ;define

    (define (getcwd)
      (g_getcwd)
    ) ;define

    (define (getlogin)
      (if (os-windows?) (getenv "USERNAME") (g_getlogin))
    ) ;define

    (define (getpid)
      (g_getpid)
    ) ;define

    (define (os-tty? fd)
      (if (not (exact-integer? fd))
        (type-error "os-tty?: fd must be an integer")
        (g_os_tty_p fd)
      ) ;if
    ) ;define

    (define (console-kbhit? . args)
      (if (null? args)
        (g_console_kbhit 0)
        (let ((timeout (car args)))
          (if (not (exact-integer? timeout))
            (type-error "console-kbhit?: timeout must be an integer")
            (g_console_kbhit timeout)
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (console-getch)
      (g_console_getch)
    ) ;define

    (define (console-raw-mode! enable)
      (if (not (boolean? enable))
        (type-error "console-raw-mode!: expected boolean")
        (g_console_raw_mode enable)
      ) ;if
    ) ;define

    ;; raw mode 下终端标志位快照，用于验证 Ctrl+C 不会被转成信号。
    ;; 返回 alist：(console-available . bool) (ctrl-c-swallowed . bool)
    ;;            (processed-input-disabled . bool) (line-input-disabled . bool)
    ;;            (echo-input-disabled . bool) (ixon-disabled . bool)
    ;;            (echo-disabled . bool) (icanon-disabled . bool)
    ;;            (isig-disabled . bool) (raw-active . bool)
    (define (console-raw-mode-state)
      (g_console_raw_mode_state)
    ) ;define

    (define (os-terminal-size)
      (g_terminal_size)
    ) ;define

    ;; urandom: 生成 n 字节的密码学安全随机数据（CSPRNG）。
    ;; 底层对接操作系统熵源（Linux getrandom / macOS getentropy /
    ;; Windows BCryptGenRandom），不可用于普通伪随机场景之外的猜测。
    (define (urandom n)
      (cond ((not (exact-integer? n))
             (type-error "urandom: length must be an exact integer" n)
            ) ;
            ((< n 0) (value-error "urandom: length must be non-negative" n))
            ((= n 0) #u8())
            (else (g_urandom n))
      ) ;cond
    ) ;define

  ) ;begin
) ;define-library
