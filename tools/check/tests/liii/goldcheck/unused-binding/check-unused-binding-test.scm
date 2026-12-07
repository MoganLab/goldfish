;; check-unused-binding
;; 检查未使用的局部绑定。
;;
;; 语法
;; ----
;; (check-unused-binding file)
;;
;; 参数
;; ----
;; file : string 要检查的 Scheme 文件。
;;
;; 返回值
;; ------
;; violations : list 按源码位置组织的 warning。

(import (scheme base)
  (liii check)
  (liii tempfile)
  (liii path)
  (liii goldcheck unused-binding)
) ;import

(check-set-mode! 'report-failed)

(define (with-source text proc)
  (with-temp-dir
    (lambda (dir)
      (let ((file (path->string (path-join dir "unused-binding.scm"))))
        (call-with-output-file file (lambda (out) (display text out)))
        (proc file)
      ) ;let
    ) ;lambda
    "gf-unused-binding-"
  ) ;with-temp-dir
) ;define

(with-source (string-append "(define top-level-unused 1)\n"
               "(define (used-parameter x) x)\n"
               "(define (unused-parameter x) 1)\n"
               "(define (local-def)\n  (define helper 1)\n  2)\n"
               "(let ((unused-let 1)) 2)\n"
               "(let* ((outer 1) (inner outer)) inner)\n"
               "(letrec ((rec (lambda () 1))) 2)\n" "(let ((_ignored 1)) 2)\n"
               "(letrec* ((unused-rec-star 1)) 2)\n"
               "(define* (optional x (unused-default x)) 1)\n"
               "(define (lambda-default) (lambda* ((x 1) (unused-y x)) 1))\n"
               "(define (record-local)\n"
               "  (define-record-type <record> (make-record value) record? (value record-value))\n"
               "  2)\n"
             ) ;string-append
  (lambda (file)
    (let ((warnings (check-unused-binding file)))
      (check (length warnings) => 7)
      (check (map (lambda (warning) (cadddr warning)) warnings)
        =>
        '("unused local binding: x" "unused local binding: helper"
          "unused local binding: unused-let" "unused local binding: rec"
          "unused local binding: unused-rec-star"
          "unused local binding: unused-default"
          "unused local binding: unused-y")
      ) ;check
    ) ;let
  ) ;lambda
) ;with-source

(with-source (string-append "(define (quoted x) '(x))\n"
               "(define (quasiquoted x) `(quoted ,x))\n"
               "(define (quasiquoted-splicing x) `(,@x))\n"
               "(define (mutated-only x) (set! x 2))\n"
               "(define (eval-opaque x) (eval 'x))\n"
               "(define (macro-opaque x) (define-syntax m (syntax-rules () ((_ ) x))) 1)\n"
             ) ;string-append
  (lambda (file)
    (let ((warnings (check-unused-binding file)))
      (check (map (lambda (warning) (cadddr warning)) warnings)
        =>
        '("unused local binding: x" "unused local binding: x")
      ) ;check
    ) ;let
  ) ;lambda
) ;with-source

;; path-mkdir 调用内部过程 ensure-one，不应当报告它；同层未引用的定义仍应报告。
(with-source "(define (f x) (define (ensure-one s) s) (define unused 0) (ensure-one x))\n"
  (lambda (file)
    (check (map cadddr (check-unused-binding file))
      =>
      '("unused local binding: unused")
    ) ;check
  ) ;lambda
) ;with-source

(check-report)
