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
  (liii path)
  (liii goldcheck)
  (liii goldcheck config)
  (liii goldcheck only)
  (liii goldcheck record-alist-misuse)
) ;import

(check-set-mode! 'report-failed)

(define (write-record-alist-file name content)
  (let ((file (path->string (path-join (path-temp-dir) name))))
    (path-write-bytes (path file) (string->utf8 content))
    file
  ) ;let
) ;define

(define (warning-messages violations)
  (map cadddr violations)
) ;define

(let ((file (write-record-alist-file "gf-record-alist-patterns.scm"
              (string-append "(define-record-type <entry>\n"
                "  (make-entry key value)\n"
                "  entry?\n"
                "  (key entry-key)\n"
                "  (value entry-value set-entry-value!))\n"
                "(define current (make-entry 'key 1))\n"
                "(assoc 'key current)\n"
                "(assq 'key (make-entry 'key 2))\n"
                "(assv 'key current)\n"
                "(car current)\n"
                "(cdr (make-entry 'key 3))\n"
                "(entry-key '((key . value)))\n"
                "(define (local)\n"
                "  (let ((item (make-entry 'local 4))) (car item)))\n"
                "(define*-record-type <option>\n"
                "  (make-option (value #f))\n"
                "  option?\n"
                "  (value option-value))\n"
                "(option-value '((value . #t)))\n"
              ) ;string-append
            ) ;write-record-alist-file
      ) ;file
     ) ;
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
  (path-unlink file #t)
) ;let

(let ((file (write-record-alist-file "gf-record-alist-clean.scm"
              (string-append "(define-record-type <entry>\n"
                "  (make-entry key value) entry? (key entry-key))\n"
                "(define current (make-entry 'key 1))\n"
                "(entry-key current)\n"
                "(define alias current)\n"
                "(assoc 'key alias)\n"
                "(assoc 'key '((key . value)))\n"
                "(entry-key '())\n"
                "(entry-key '(key))\n"
                "(let ((make-entry list)) (car (make-entry 'key 1)))\n"
                "(let make-entry () (car (make-entry)))\n"
                "(lambda () (car current))\n"
                "(define changed (make-entry 'key 2))\n"
                "(set! changed '())\n"
                "(car changed)\n"
                "(define (shadow make-entry) (car (make-entry)))\n"
              ) ;string-append
            ) ;write-record-alist-file
      ) ;file
     ) ;
  (check (check-record-alist-misuse file) => '())
  (path-unlink file #t)
) ;let

(let ((file (write-record-alist-file "gf-record-alist-rebound-constructor.scm"
              "(define-record-type <entry> (make-entry) entry?)\n(set! make-entry list)\n(car (make-entry))\n"
            ) ;write-record-alist-file
      ) ;file
     ) ;
  (check (check-record-alist-misuse file) => '())
  (path-unlink file #t)
) ;let

(let ((file (write-record-alist-file "gf-record-alist-ambiguous-constructor.scm"
              "(define-record-type <entry> (make-record) entry?)\n(define-record-type <other> (make-record) other?)\n(car (make-record))\n"
            ) ;write-record-alist-file
      ) ;file
     ) ;
  (check (check-record-alist-misuse file) => '())
  (path-unlink file #t)
) ;let

(let* ((file (write-record-alist-file "gf-record-alist-config.scm"
               "(define-record-type <entry> (make-entry) entry?)\n(car (make-entry))\n"
             ) ;write-record-alist-file
       ) ;file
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
  (path-unlink file #t)
) ;let*

(check-report)
