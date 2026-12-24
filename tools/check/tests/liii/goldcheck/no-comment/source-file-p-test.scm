;; source-file?
;; 判断文件是否为应执行 no-comment 检查的源代码文件。
;;
;; 语法
;; ----
;; (source-file? file-path)
;;
;; 参数
;; ----
;; file-path : string
;; 文件路径。
;;
;; 返回值
;; ------
;; boolean
;; 源代码文件返回 #t；tests/ 路径段下或 -test.scm 结尾的文件返回 #f。

(import (scheme base) (liii check) (liii goldcheck no-comment))

(check-set-mode! 'report-failed)

(check (source-file? "goldfish/liii/os.scm") => #t)
(check (source-file? "library/liii/path.scm") => #t)
(check (source-file? "tests/foo.scm") => #f)
(check (source-file? "goldfish/tests/liii/x-test.scm") => #f)
(check (source-file? "foo/x-test.scm") => #f)
(check (source-file? "goldfish/liii/foo-test.scm") => #f)
(check (source-file? "tools/check/liii/goldcheck.scm") => #t)

(check-report)
