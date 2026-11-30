;; check-unbound-identifier
;; 检查确定可分析表达式中的未绑定标识符。
;;
;; 语法
;; ----
;; (check-unbound-identifier file . roots)
;;
;; 参数
;; ----
;; file : string       要检查的 Scheme 文件路径
;; roots : list        可选的库搜索根目录
;;
;; 返回值
;; ------
;; violations : list   按文件、行号和标识符组织的警告

(import (scheme base)
  (scheme file)
  (liii list)
  (liii check)
  (liii path)
  (liii goldcheck unbound-identifier)
) ;import

(check-set-mode! 'report-failed)

(define (write-test-file name content)
  (let ((file (path->string (path-join (path-temp-dir) name))))
    (path-write-bytes (path file) (string->utf8 content))
    file
  ) ;let
) ;define

(define (warning-names violations)
  (map cadddr violations)
) ;define

(let ((file (write-test-file "gf-unbound-identifier.scm"
              (string-append "(define bound 1)\n" "(define (local arg)\n"
                "  (let ((a arg))\n" "    (let* ((b a))\n"
                "      (letrec ((c b))\n" "        (let-values (((d) c))\n"
                "          (let*-values (((e) d))\n"
                "            (case-lambda (() e))))))))\n"
                "(define record-ok (make-record 1))\n"
                "(define bad missing-name)\n" "(define quoted '(quoted-name))\n"
                "(define quasi `(data ,bound ,missing-quasi))\n"
                "(define macro-ok (define-syntax local-macro))\n"
                "(define* (keyword-ok x (y 2) :allow-other-keys) x)\n"
                "(define read-ok read)\n" "(define cdddr-ok cdddr)\n"
              ) ;string-append
            ) ;write-test-file
      ) ;file
     ) ;
  (let ((violations (check-unbound-identifier file '())))
    (check (warning-names violations)
      =>
      '("make-record" "missing-name" "missing-quasi")
    ) ;check
  ) ;let
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-free-record.scm"
              (string-append "(define-record-type <record>\n"
                "  (make-record value)\n" "  record?\n"
                "  (fields (value record-value)))\n"
                "(define ok (make-record 1))\n"
                "(define ok2 (record-value (make-record 1)))\n"
              ) ;string-append
            ) ;write-test-file
      ) ;file
     ) ;
  (check (check-unbound-identifier file '()) => '())
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-free-define-star.scm"
              "(define* (optional-arg x (y 1)) x y)\n"
            ) ;write-test-file
      ) ;file
     ) ;
  (check (check-unbound-identifier file '()) => '())
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-free-internal-define.scm"
              (string-append "(define (outer x)\n"
                "  (define (helper y) y)\n"
                "  (helper x))\n"
              ) ;string-append
            ) ;write-test-file
      ) ;file
     ) ;
  (check (check-unbound-identifier file '()) => '())
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-free-do.scm"
              "(define loop (lambda () (do ((i 0 (if #t i missing-step))) (#t i))))\n"
            ) ;write-test-file
      ) ;file
     ) ;
  (let ((violations (check-unbound-identifier file '())))
    (check (warning-names violations) => '("missing-step"))
  ) ;let
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-free-quasiquote.scm"
              "(define quasi `(data ,missing-nested))\n"
            ) ;write-test-file
      ) ;file
     ) ;
  (let ((violations (check-unbound-identifier file '())))
    (check (warning-names violations) => '("missing-nested"))
  ) ;let
  (path-unlink file #t)
) ;let

(let ((file (write-test-file "gf-record-bindings.scm"
              (string-append "(define-record-type <r> (make-r field) r? (field get-r set-r!))\n"
                "(define*-record-type <s> (make-s (slot missing-default)) s? (slot get-s))\n"
                "(define* (read-s x (y x) (z missing-init)) (get-s (make-s :slot y)))\n"
                "(define* (run) (set-r! (make-r 1) (s? (read-s 0))) missing-body)\n"
                "(define leaked field)\n" "(define type-is-syntax <r>)\n"
              ) ;string-append
            ) ;write-test-file
      ) ;file
     ) ;
  (check (warning-names (check-unbound-identifier file '()))
    =>
    '("missing-default" "missing-init" "missing-body" "field" "<r>")
  ) ;check
  (path-unlink file #t)
) ;let

(check-report)
