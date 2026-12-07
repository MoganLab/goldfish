;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;;

(define-library (liii goldcheck unused-import internal scan)
  (import (scheme base)
    (liii list)
    (liii goldcheck analysis import)
    (liii goldcheck path)
    (liii goldcheck type-hint env)
    (liii goldcheck type-hint parse)
    (only (liii goldcheck unbound-identifier internal bindings)
      %definition-names
      %formals
    ) ;only
  ) ;import
  (export %scan-unused-import)
  (begin
    (define %syntax-names
      '(begin define define* define-record-type define*-record-type lambda
         lambda* let let* letrec letrec* let-values let*-values named-let do
         case-lambda if cond and or not set! quote quasiquote unquote
         unquote-splicing import export define-library define-syntax
         define-macro let-syntax letrec-syntax syntax-rules syntax-case
         cond-expand else =>)
    ) ;define

    (define (%name-starts-underscore? name)
      (and (symbol? name)
        (> (string-length (symbol->string name)) 0)
        (char=? (string-ref (symbol->string name) 0) #\_)
      ) ;and
    ) ;define

    (define (%public-mappings mapping)
      (filter
        (lambda (entry) (not (%name-starts-underscore? (car entry))))
        mapping
      ) ;filter
    ) ;define

    (define (%opaque-form? form)
      (and (pair? form)
        (or (memq (car form)
              '(eval define-syntax define-macro let-syntax letrec-syntax
                 syntax-rules syntax-case let-values let*-values do receive
                 case-lambda)
            ) ;memq
          (and (pair? (cdr form))
            (eq? (car form) 'quote)
            (pair? (cadr form))
            (memq (caadr form) '(syntax-rules syntax-case))
          ) ;and
        ) ;or
      ) ;and
    ) ;define

    (define (%mark-unknown! imports)
      (for-each (lambda (item) (vector-set! (caddr item) 1 #t)) imports)
    ) ;define

    (define (%mark-name-used! name env)
      (cond ((null? env) #f)
            ((eq? (caar env) name)
             (let ((target (cdar env)))
               (if target
                 (begin
                   (vector-set! target 1 #t)
                   (%mark-name-used! name (cdr env))
                 ) ;begin
                 #f
               ) ;if
             ) ;let
            ) ;
            (else (%mark-name-used! name (cdr env)))
      ) ;cond
    ) ;define

    (define (%scan-quasiquote form env imports)
      (let scan
        ((x (cadr form)) (depth 1))
        (cond ((not (pair? x)) '())
              ((and (memq (car x) ',unquote-splicing) (pair? (cdr x)))
               (%mark-name-used! (car x) env)
               (if (= depth 1)
                 (%scan-expression (cadr x) env imports)
                 (scan (cadr x) (- depth 1))
               ) ;if
              ) ;
              ((and (eq? (car x) 'quasiquote) (pair? (cdr x)))
               (%mark-name-used! 'quasiquote env)
               (scan (cadr x) (+ depth 1))
              ) ;
              (else (append (scan (car x) depth) (scan (cdr x) depth)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%scan-body body env imports)
      (let* ((names (apply append (map %definition-names body)))
             (body-env
               (append (map (lambda (name) (cons name #f)) names) env)
             ) ;body-env
            ) ;
        (%scan-sequence body body-env imports)
      ) ;let*
    ) ;define

    (define (%scan-formals formals env)
      (let ((names (%formals formals)))
        (and names (append (map (lambda (name) (cons name #f)) names) env))
      ) ;let
    ) ;define

    (define (%binding-name binding)
      (and (pair? binding) (symbol? (car binding)) (car binding))
    ) ;define

    (define (%binding-expression binding)
      (and (pair? binding) (pair? (cdr binding)) (cadr binding))
    ) ;define

    (define (%scan-default-expressions params env imports)
      (%scan-sequence
        (map cadr (filter (lambda (p) (and (pair? p) (pair? (cdr p)))) params))
        env
        imports
      ) ;%scan-sequence
    ) ;define

    (define (%scan-sequence forms env imports)
      (if (not (pair? forms))
        '()
        (append (%scan-expression (car forms) env imports)
          (%scan-sequence (cdr forms) env imports)
        ) ;append
      ) ;if
    ) ;define

    (define (%scan-let form env imports kind)
      (let* ((rest (cdr form))
             (named? (and (memq kind '(let named-let)) (pair? rest) (symbol? (car rest))))
             (name (and named? (car rest)))
             (bindings (if named? (cadr rest) (car rest)))
             (body (if named? (cddr rest) (cdr rest)))
             (names (map %binding-name bindings))
             (binding-env
               (append (map (lambda (n) (cons n #f)) names) env)
             ) ;binding-env
             (loop-env (if name (cons (cons name #f) binding-env) binding-env))
             (initial-env (if (eq? kind 'letrec) binding-env env))
             (initials (%scan-sequence (map %binding-expression bindings) initial-env imports)
             ) ;initials
            ) ;
        (if (eq? kind 'let*)
          (let loop
            ((rest bindings) (current env) (acc '()))
            (if (null? rest)
              (append acc (%scan-body body current imports))
              (let* ((binding (car rest))
                     (name (%binding-name binding))
                     (expr (%binding-expression binding))
                     (result (%scan-expression expr current imports))
                    ) ;
                (loop (cdr rest) (cons (cons name #f) current) (append acc result))
              ) ;let*
            ) ;if
          ) ;let
          (append initials (%scan-body body loop-env imports))
        ) ;if
      ) ;let*
    ) ;define

    (define (%scan-expression form env imports)
      (when (and (pair? form) (symbol? (car form)))
        (%mark-name-used! (car form) env)
      ) ;when
      (cond ((symbol? form) (%mark-name-used! form env) '())
            ((not (pair? form)) '())
            ((eq? (car form) 'quote) '())
            ((eq? (car form) 'quasiquote)
             (if (pair? (cdr form)) (%scan-quasiquote form env imports) '())
            ) ;
            ((%opaque-form? form) (%mark-unknown! imports) '())
            ((memq (car form) '(lambda lambda*))
             (if (and (pair? (cdr form)) (pair? (cddr form)))
               (let ((body-env (%scan-formals (cadr form) env)))
                 (if body-env
                   (append (if (eq? (car form) 'lambda*)
                             (%scan-default-expressions (cadr form) body-env imports)
                             '()
                           ) ;if
                     (%scan-body (cddr form) body-env imports)
                   ) ;append
                   '()
                 ) ;if
               ) ;let
               '()
             ) ;if
            ) ;
            ((memq (car form) '(let letrec letrec* named-let))
             (if (pair? (cdr form))
               (%scan-let form env imports (if (eq? (car form) 'letrec*) 'letrec (car form)))
               '()
             ) ;if
            ) ;
            ((eq? (car form) 'let*)
             (if (and (pair? (cdr form)) (pair? (cddr form)))
               (%scan-let form env imports 'let*)
               '()
             ) ;if
            ) ;
            ((memq (car form) '(define define*))
             (if (and (pair? (cdr form)) (pair? (cadr form)) (pair? (cddr form)))
               (let* ((target (cadr form))
                      (params (cdr target))
                      (body-env (%scan-formals params env))
                     ) ;
                 (if body-env
                   (append (if (eq? (car form) 'define*)
                             (%scan-default-expressions params body-env imports)
                             '()
                           ) ;if
                     (%scan-body (cddr form) body-env imports)
                   ) ;append
                   '()
                 ) ;if
               ) ;let*
               (if (and (pair? (cdr form)) (pair? (cddr form)))
                 (%scan-sequence (cddr form) env imports)
                 '()
               ) ;if
             ) ;if
            ) ;
            ((memq (car form)
               '(define-record-type define*-record-type import export
                  define-library)
             ) ;memq
             '()
            ) ;
            ((eq? (car form) 'set!)
             (if (and (pair? (cdr form)) (pair? (cddr form)))
               (%scan-expression (caddr form) env imports)
               '()
             ) ;if
            ) ;
            ((memq (car form) %syntax-names) (%scan-sequence (cdr form) env imports))
            (else (%scan-sequence form env imports))
      ) ;cond
    ) ;define

    (define (%library-body forms info)
      (if (not info)
        forms
        (let loop
          ((rest forms))
          (cond ((null? rest) '())
                ((and (pair? (car rest)) (eq? (caar rest) 'define-library)) (cddr (car rest)))
                (else (loop (cdr rest)))
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (%import-forms body)
      (if (not (pair? body))
        '()
        (append
          (if (and (pair? (car body)) (eq? (caar body) 'import))
            (map
              (lambda (clause) (list clause (form-line (car body))))
              (cdar body)
            ) ;map
            '()
          ) ;if
          (%import-forms (cdr body))
        ) ;append
      ) ;if
    ) ;define

    (define (%unused-warning file line clause)
      (list 'unused-import
        (relativize-path file)
        line
        (string-append "import clause appears unused: " (object->string clause))
      ) ;list
    ) ;define

    (define (%resolved-import item roots)
      (let* ((clause (car item))
             (line (cadr item))
             (mapping (normalize-import-mapping clause roots))
            ) ;
        (if (or (not (pair? mapping)) (eq? (car mapping) 'indeterminate))
          #f
          (let ((mapping (%public-mappings mapping)))
            (if (null? mapping) #f (list clause line mapping))
          ) ;let
        ) ;if
      ) ;let*
    ) ;define

    (define (%unused-import-warnings file imports)
      (map (lambda (item) (%unused-warning file (cadr item) (car item)))
        (filter
          (lambda (item) (not (vector-ref (caddr item) 1)))
          imports
        ) ;filter
      ) ;map
    ) ;define

    (define (%scan-unused-import file . maybe-roots)
      (let* ((forms (read-all-forms file))
             (info (parse-library-file file))
             (body (%library-body forms info))
             (clauses (%import-forms body))
             (imports '())
             (env '())
             (roots (if (null? maybe-roots) (all-hint-roots) (car maybe-roots)))
            ) ;
        (for-each
          (lambda (item)
            (let ((resolved (%resolved-import item roots)))
              (when resolved
                (let* ((clause (car resolved))
                       (line (cadr resolved))
                       (mapping (caddr resolved))
                       (tracker (vector clause #f line))
                      ) ;
                  (set! imports (cons (list clause line tracker mapping) imports))
                  (for-each
                    (lambda (entry) (set! env (cons (cons (car entry) tracker) env)))
                    mapping
                  ) ;for-each
                ) ;let*
              ) ;when
            ) ;let
          ) ;lambda
          clauses
        ) ;for-each
        (let* ((imports (reverse imports))
               (env
                 (append (map (lambda (name) (cons name #f)) (apply append (map %definition-names body)))
                   env
                 ) ;append
               ) ;env
               (exports (if info (lib-export-entries info) '()))
              ) ;
          (for-each (lambda (entry) (%mark-name-used! (cdr entry) env)) exports)
          (%scan-body body env imports)
          (%unused-import-warnings file imports)
        ) ;let*
      ) ;let*
    ) ;define
  ) ;begin
) ;define-library
