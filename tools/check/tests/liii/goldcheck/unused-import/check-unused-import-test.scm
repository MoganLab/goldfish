;; check-unused-import
;; 检查未使用的 import 子句。
;;
;; 语法
;; ----
;; (check-unused-import file . roots)
;;
;; 参数
;; ----
;; file : string 要检查的 Scheme 文件。
;; roots : list 可选的库搜索根目录。
;;
;; 返回值
;; ------
;; violations : list 按源码位置组织的 warning。

(import (scheme base)
  (liii check)
  (liii tempfile)
  (liii path)
  (liii goldcheck unused-import)
) ;import

(check-set-mode! 'report-failed)

(define (with-source text proc)
  (with-temp-dir
    (lambda (dir)
      (let ((file (path->string (path-join dir "unused-import.scm"))))
        (call-with-output-file file (lambda (out) (display text out)))
        (proc file)
      ) ;let
    ) ;lambda
    "gf-unused-import-"
  ) ;with-temp-dir
) ;define

(define roots '("tests/resources"))

(with-source "(import (only (analysis first) local-name))\n(local-name 1)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n(+ 1 2)\n"
  (lambda (file)
    (let ((warnings (check-unused-import file roots)))
      (check (length warnings) => 1)
      (check (caar warnings) => 'unused-import)
      (check (caddr (car warnings)) => 1)
    ) ;let
  ) ;lambda
) ;with-source

(with-source "(import (only (analysis first) local-name shared-name))\n(shared-name 1 2)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (prefix (analysis first) src-))\n(src-local-name 1)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (rename (analysis first) (local-name renamed)))\n(renamed 1)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) local-name) (only (analysis first) local-name))\n(local-name 1)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n(let ((local-name (lambda (x) x))) (local-name 1))\n"
  (lambda (file) (check (length (check-unused-import file roots)) => 1))
) ;with-source

(with-source "(define-library (analysis reexport-test)\n  (import (only (analysis first) local-name))\n  (export local-name)\n)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) _private))\n'(_private)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n'local-name\n"
  (lambda (file) (check (length (check-unused-import file roots)) => 1))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n`(form ,@local-name)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n(letrec* ((local-name 1)) 2)\n"
  (lambda (file) (check (length (check-unused-import file roots)) => 1))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n(named-let loop ((local-name 1)) 2)\n"
  (lambda (file) (check (length (check-unused-import file roots)) => 1))
) ;with-source

(with-source "(import (only (missing library) unknown))\n(+ 1 2)\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(with-source "(import (only (liii string) string-contains?))\n(string-contains? \"abc\" \"a\")\n"
  (lambda (file) (check (check-unused-import file) => '()))
) ;with-source

(with-source "(import (scheme base))\n(let ((value 1)) value)\n"
  (lambda (file) (check (length (check-unused-import file)) => 1))
) ;with-source

(with-source "(import (only (analysis first) local-name))\n(define-syntax use-name (syntax-rules () ((_ ) local-name)))\n"
  (lambda (file) (check (check-unused-import file roots) => '()))
) ;with-source

(check-report)
