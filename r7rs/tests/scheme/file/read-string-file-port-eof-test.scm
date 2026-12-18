;; read-string file-port EOF
;; read-string 的文件端口分支在 EOF 处应返回 eof-object（而非零长度字符串），
;; 与字符串端口/通用端口分支一致，使依赖 EOF 终止循环的调用方不会无限循环。
;;
;; 语法
;; ----
;; (read-string k port)
;;
;; 参数
;; ----
;; k : exact-integer?
;; port : input-port?
;;
;; 返回值
;; ----
;; string? 或 eof-object?
;;
;; 背景：open-input-file 会把不超过 MAX_SIZE_FOR_FILE_TO_STRING_PORT_CONVERSION
;; （约 10MB）的文件就地转为字符串端口，因此要真正走 read-string 的文件端口
;; 分支，需要打开一个超过该阈值的文件。

(import (liii check))
(import (liii path) (liii tempfile) (scheme base) (scheme file))

(check-set-mode! 'report-failed)

;; MAX_SIZE_FOR_FILE_TO_STRING_PORT_CONVERSION = 10000000，写入 10000001 字节
;; 使其超过阈值，从而 open-input-file 走文件端口分支。

(define file-size 10000001)

(with-temp-dir
  (lambda (dir)
    (let ((big-file (path->string (path-join dir "big-read-string.txt"))))
      ;; 写入 file-size 个字节
      (let ((out (open-binary-output-file big-file)))
        (let loop
          ((n 0))
          (when (< n file-size)
            (write-u8 65 out)
            (loop (+ n 1))
          ) ;when
        ) ;let
        (close-output-port out)
      ) ;let
      ;; 以文件端口打开（文件大于阈值，不会被转为字符串端口）
      (call-with-input-file big-file
        (lambda (port)
          ;; 先读走全部内容，再读一次应得到 eof-object（而非空字符串）
          (let ((s (read-string file-size port)))
            (check (string-length s) => file-size)
          ) ;let
          ;; 此时端口已到末尾，read-string 应返回 eof-object
          (check (eof-object? (read-string 1 port)) => #t)
          ;; 连续再读仍是 eof-object
          (check (eof-object? (read-string 10 port)) => #t)
        ) ;lambda
      ) ;call-with-input-file
      (delete-file big-file)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 显式请求 0 字节仍应返回空字符串（nchars==0 的既有行为保持不变）
(let ((p (open-input-string "abc")))
  (check (read-string 0 p) => "")
) ;let

(check-report)
