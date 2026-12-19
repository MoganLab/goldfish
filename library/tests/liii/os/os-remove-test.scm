;; os-remove
;; 删除文件。
;;
;; 语法
;; ----
;; (os-remove path)
;;
;; 参数
;; ----
;; path : string?
;; 要删除的文件路径。
;;
;; 返回值
;; -----
;; boolean?
;; 成功返回 #t。
;;
;; 错误处理
;; ----
;; type-error
;; 当 path 不是字符串时抛出错误。
;;
;; file-not-found-error
;; 当文件不存在时抛出错误。
;;
;; value-error
;; 当尝试删除目录时抛出错误（提示使用 rmdir）。

;; ; 基本功能测试

(import (liii check) (liii os))

(check-set-mode! 'report-failed)

(when (or (os-macos?) (os-linux?))
  ;; 测试 os-remove
  (let ((test-file (string-append (os-temp-dir) "/test_remove.txt")))
    ;; 创建临时文件
    (with-output-to-file test-file (lambda () (display "test data")))
    ;; 验证文件存在
    (check-true (file-exists? test-file))
    ;; 删除文件
    (check-true (os-remove test-file))
    ;; 验证文件已删除
    (check-false (file-exists? test-file))
  ) ;let
) ;when

;; ; 错误测试
(check-catch 'type-error (os-remove 123))
(check-catch 'type-error (os-remove #\a))
(check-catch 'file-not-found-error (os-remove "/nonexistent/file"))

;; ; 测试 os-remove 对目录的提示
(let ((test-dir (string-append (os-temp-dir) (string (os-sep)) "test_dir")))
  ;; 创建临时目录
  (when (not (file-exists? test-dir))
    (mkdir test-dir)
  ) ;when
  ;; 尝试删除目录，应提示使用 rmdir
  (check-catch 'value-error (os-remove test-dir))
  ;; 清理
  (rmdir test-dir)
  (when (file-exists? test-dir)
    (display* test-dir " failed to remove \n")
  ) ;when
) ;let

(check-report)
