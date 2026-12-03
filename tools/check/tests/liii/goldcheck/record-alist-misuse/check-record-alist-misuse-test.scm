;; check-record-alist-misuse
;; 检查已知记录值与 alist / pair 操作混用的静态警告。
;;
;; 语法
;; ----
;; (check-record-alist-misuse file)
;;
;; 参数
;; ----
;; file : string 要检查的 Scheme 文件。
;;
;; 返回值
;; ------
;; violations : list 按源码位置组织的 record-alist-misuse 警告。

(import (scheme base)
  (liii check)
  (liii json)
  (liii os)
  (liii goldcheck)
  (liii goldcheck config)
  (liii goldcheck only)
  (liii goldcheck record-alist-misuse)
) ;import

(check-set-mode! 'report-failed)

(define (resource-file name)
  (let ((local (string-append "tests/resources/record-alist-misuse/" name))
        (alt (string-append "tools/check/tests/resources/record-alist-misuse/" name))
       ) ;
    (if (access local 'R_OK) local alt)
  ) ;let
) ;define

(define (warning-messages violations)
  (map cadddr violations)
) ;define

(let ((file (resource-file "gf-record-alist-patterns.scm")))
  (let ((violations (check-record-alist-misuse file)))
    (check (map car violations)
      =>
      '(record-alist-misuse record-alist-misuse record-alist-misuse
         record-alist-misuse record-alist-misuse record-alist-misuse
         record-alist-misuse record-alist-misuse
       )
    ) ;check
    (check (warning-messages violations)
      =>
      '("assoc applied to a record value as an alist"
        "assq applied to a record value as an alist"
        "assv applied to a record value as an alist"
        "car applied to a record value"
        "cdr applied to a record value"
        "entry-key applied to a quoted alist"
        "car applied to a record value"
        "option-value applied to a quoted alist"
      )
    ) ;check
  ) ;let
) ;let

(let ((file (resource-file "gf-record-alist-clean.scm")))
  (check (check-record-alist-misuse file) => '())
) ;let

(let ((file (resource-file "gf-record-alist-rebound-constructor.scm")))
  (check (check-record-alist-misuse file) => '())
) ;let

(let ((file (resource-file "gf-record-alist-ambiguous-constructor.scm")))
  (check (check-record-alist-misuse file) => '())
) ;let

(let* ((file (resource-file "gf-record-alist-config.scm"))
       (enabled (string->json
                  "{\"rules\":{\"record-alist-misuse\":{\"enabled\":true}}}"
                ) ;string->json
       ) ;enabled
       (disabled (string->json
                   "{\"rules\":{\"record-alist-misuse\":{\"enabled\":false}}}"
                 ) ;string->json
       ) ;disabled
       (excluded (string->json
                   "{\"rules\":{\"record-alist-misuse\":{\"enabled\":true}},\"excludes\":{\"record-alist-misuse\":[\"*gf-record-alist-config.scm\"]}}"
                 ) ;string->json
       ) ;excluded
       (only-cfg (restrict-check-config (load-check-config) "record-alist-misuse"))
      ) ;
  (check (length (%check-file-rule-record-alist-misuse file enabled '())) => 1)
  (check (%check-file-rule-record-alist-misuse file disabled '()) => '())
  (check (%check-file-rule-record-alist-misuse file excluded '()) => '())
  (check (check-rule-enabled? only-cfg "record-alist-misuse") => #t)
  (let ((only-violations (check-file file only-cfg)))
    (check (map car only-violations) => '(record-alist-misuse))
    (check (map caddr only-violations) => '(2))
    (check (map cadddr only-violations) => '("car applied to a record value"))
  ) ;let
) ;let*

(check-report)
