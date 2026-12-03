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
  (liii tempfile)
  (liii goldcheck)
  (liii goldcheck config)
  (liii goldcheck only)
  (liii goldcheck record-alist-misuse)
) ;import

(check-set-mode! 'report-failed)

;; 每个 form 单独写一行，以便检查诊断的位置；只读取输入，不执行它。

(define (with-source forms proc)
  (with-temp-dir
    (lambda (dir)
      (let ((file (path->string (path-join dir "record-input.scm"))))
        (call-with-output-file file
          (lambda (out) (for-each (lambda (form) (write form out) (newline out)) forms))
        ) ;call-with-output-file
        (proc file)
      ) ;let
    ) ;lambda
    "gf-record-alist-"
  ) ;with-temp-dir
) ;define

(define entry
  '(define-record-type <entry>
     (make-entry key value)
     entry?
     (key entry-key)
     (value entry-value set-entry-value!))
) ;define

(define r '(define-record-type <r> (make-r) r?))

(with-source
  (cons entry
    '((define current (make-entry 'key 1))
      (assoc 'key current)
      (assq 'key (make-entry 'key 2))
      (assv 'key current)
      (car current)
      (cdr (make-entry 'key 3))
      (entry-key '((key . value)))
      (define (local) (let ((item (make-entry 'local 4))) (car item)))
      (define*-record-type <option>
        (make-option (value #f))
        option?
        (value option-value))
      (option-value '((value . #t))))
  ) ;cons
  (lambda (file)
    (let ((warnings (check-record-alist-misuse file)))
      (check (map caddr warnings) => '(3 4 5 6 7 8 9 11))
      (check (map cadddr warnings)
        =>
        '("assoc applied to a record value as an alist"
          "assq applied to a record value as an alist"
          "assv applied to a record value as an alist"
          "car applied to a record value" "cdr applied to a record value"
          "entry-key applied to a quoted alist" "car applied to a record value"
          "option-value applied to a quoted alist")
      ) ;check
    ) ;let
  ) ;lambda
) ;with-source

(define (check-lines forms expected)
  (with-source forms
    (lambda (file) (check (map caddr (check-record-alist-misuse file)) => expected))
  ) ;with-source
) ;define

(check-lines
  (cons entry
    '((define current (make-entry 'key 1))
      (entry-key current)
      (define alias current)
      (assoc 'key alias)
      (assoc 'key '((key . value)))
      (entry-key '())
      (entry-key '(key))
      (let ((make-entry list)) (car (make-entry 'key 1)))
      (let make-entry () (car (make-entry)))
      (lambda () (car current))
      (define changed (make-entry 'key 2))
      (set! changed '())
      (car changed)
      (define (shadow make-entry) (car (make-entry))))
  ) ;cons
  '()
) ;check-lines
(check-lines (list r '(set! make-r list) '(car (make-r))) '())
(check-lines (list r '(define-record-type <other> (make-r) other?) '(car (make-r)))
  '()
) ;check-lines

;; 宏模板、已变值、循环参数和遮蔽不能制造告警；内层 let 不能掩盖确定的误用。
(check-lines
  (cons r
    '((define-syntax recognize-let
        (syntax-rules (let) ((_ let) #t) ((_ other) #f)))
      (let ((x (make-r))) (let () (set! x '(ok))) (car x))
      (let* ((x (make-r)) (y (set! x '(ok)))) (car x))
      (let loop ((x (make-r)) (again #t)) (if again (loop '(ok) #f) (car x)))
      (let ((x (make-r))) (let () (car x)))
      (let ((x (make-r))) (let ((x '(ok))) (car x)))
      (let ((x (make-r))) (let ((x '())) (set! x '(ok))) (car x))
      (define-syntax template (syntax-rules () ((_) (car (make-r)))))
      (let* ((x (make-r)) (x '(ok))) (car x))
      (let loop ((x '(ok))) (car (make-r)))
      (car (make-r)))
  ) ;cons
  '(6 8 11 12)
) ;check-lines

;; 子句的标签和形参不是调用；但实际求值的分支仍要检查。
(check-lines
  (cons r
    '((case 'car ((car (make-r)) #t) (else #f))
      (lambda* (make-r) (car (make-r)))
      (cond ((car (make-r)) #t) (else #f))
      (case 'a ((b) #f) (else (car (make-r)))))
  ) ;cons
  '(4 5)
) ;check-lines

(with-source (list r '(car (make-r)))
  (lambda (file)
    (let ((disabled (string->json "{\"rules\":{\"record-alist-misuse\":{\"enabled\":false}}}")
          ) ;disabled
          (excluded (string->json "{\"rules\":{\"record-alist-misuse\":{\"enabled\":true}},\"excludes\":{\"record-alist-misuse\":[\"*record-input.scm\"]}}"
                    ) ;string->json
          ) ;excluded
          (only-cfg (restrict-check-config (load-check-config) "record-alist-misuse"))
         ) ;
      (check (%check-file-rule-record-alist-misuse file disabled '()) => '())
      (check (%check-file-rule-record-alist-misuse file excluded '()) => '())
      (check (check-rule-enabled? only-cfg "record-alist-misuse") => #t)
      (let ((warnings (check-file file only-cfg)))
        (check (map car warnings) => '(record-alist-misuse))
        (check (map caddr warnings) => '(2))
        (check (map cadddr warnings) => '("car applied to a record value"))
      ) ;let
    ) ;let
  ) ;lambda
) ;with-source

(check-report)
