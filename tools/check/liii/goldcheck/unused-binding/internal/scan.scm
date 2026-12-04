;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;;

(define-library (liii goldcheck unused-binding internal scan)
  (import (scheme base)
    (liii list)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (only (liii goldcheck unbound-identifier internal bindings)
      %definition-names
      %formals
    ) ;only
  ) ;import
  (export %scan-unused-binding)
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

    (define (%candidate name form)
      (if (%name-starts-underscore? name) #f (vector name 0 (form-line form) #f))
    ) ;define
    (define (%entry name candidate)
      (cons name candidate)
    ) ;define

    (define (%lookup name env)
      (let loop
        ((rest env))
        (cond ((null? rest) #f)
              ((eq? (caar rest) name) (cdar rest))
              (else (loop (cdr rest)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%mark-unknown! env)
      (for-each
        (lambda (entry)
          (let ((candidate (cdr entry)))
            (when (vector? candidate)
              (vector-set! candidate 3 #t)
            ) ;when
          ) ;let
        ) ;lambda
        env
      ) ;for-each
    ) ;define

    (define (%warning file candidate)
      (list 'unused-binding
        (relativize-path file)
        (vector-ref candidate 2)
        (string-append "unused local binding: "
          (symbol->string (vector-ref candidate 0))
        ) ;string-append
      ) ;list
    ) ;define

    (define (%unused-warnings file candidates)
      (map (lambda (candidate) (%warning file candidate))
        (filter
          (lambda (candidate)
            (and (vector? candidate)
              (= (vector-ref candidate 1) 0)
              (not (vector-ref candidate 3))
            ) ;and
          ) ;lambda
          candidates
        ) ;filter
      ) ;map
    ) ;define

    (define (%collect-definitions forms)
      (if (not (pair? forms))
        '()
        (let ((form (car forms)))
          (append
            (cond
             ((and (pair? form) (eq? (car form) 'begin)) (%collect-definitions (cdr form)))
             ((and (pair? form) (memq (car form) '(define define*)) (pair? (cdr form)))
              (let* ((target (cadr form)) (name (if (pair? target) (car target) target)))
                (if (symbol? name) (list (cons name form)) '())
              ) ;let*
             ) ;
             (else '())
            ) ;cond
            (%collect-definitions (cdr forms))
          ) ;append
        ) ;let
      ) ;if
    ) ;define

    (define (%collect-record-names forms)
      (if (not (pair? forms))
        '()
        (let ((form (car forms)))
          (append
            (if (and (pair? form) (eq? (car form) 'begin))
              (%collect-record-names (cdr form))
              (if (and (pair? form) (memq (car form) '(define-record-type define*-record-type)))
                (map (lambda (name) (cons name form)) (%definition-names form))
                '()
              ) ;if
            ) ;if
            (%collect-record-names (cdr forms))
          ) ;append
        ) ;let
      ) ;if
    ) ;define

    (define (%bindings-from-definitions definitions)
      (map
        (lambda (definition)
          (%entry (car definition) (%candidate (car definition) (cdr definition)))
        ) ;lambda
        definitions
      ) ;map
    ) ;define

    (define (%shadow-bindings definitions)
      (map (lambda (definition) (%entry (car definition) #f)) definitions)
    ) ;define

    (define (%scan-quasiquote file form env)
      (let scan
        ((x (cadr form)) (depth 1))
        (cond ((not (pair? x)) '())
              ((and (memq (car x) ',unquote-splicing) (pair? (cdr x)))
               (if (= depth 1)
                 (%scan-expression file (cadr x) env)
                 (scan (cadr x) (- depth 1))
               ) ;if
              ) ;
              ((and (eq? (car x) 'quasiquote) (pair? (cdr x))) (scan (cadr x) (+ depth 1)))
              (else (append (scan (car x) depth) (scan (cdr x) depth)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%scan-body file body env)
      (let* ((definitions (%collect-definitions body))
             (records (%collect-record-names body))
             (candidates
               (map (lambda (definition) (%candidate (car definition) (cdr definition)))
                 definitions
               ) ;map
             ) ;candidates
             (body-env (append (%bindings-from-definitions definitions) (%shadow-bindings records) env)
             ) ;body-env
             (nested (%scan-sequence file body body-env))
            ) ;
        (append nested (%unused-warnings file candidates))
      ) ;let*
    ) ;define

    (define (%scan-formals formals form env)
      (let ((names (%formals formals)))
        (if names
          (let ((candidates (map (lambda (name) (%candidate name form)) names)))
            (list
              (append (map (lambda (name candidate) (%entry name candidate)) names candidates)
                env
              ) ;append
              candidates
            ) ;list
          ) ;let
          #f
        ) ;if
      ) ;let
    ) ;define

    (define (%default-expressions formals)
      (map cadr (filter (lambda (p) (and (pair? p) (pair? (cdr p)))) formals))
    ) ;define

    (define (%binding-name binding)
      (and (pair? binding) (symbol? (car binding)) (car binding))
    ) ;define

    (define (%binding-expression binding)
      (and (pair? binding) (pair? (cdr binding)) (cadr binding))
    ) ;define

    (define (%scan-sequence file forms env)
      (if (not (pair? forms))
        '()
        (append (%scan-expression file (car forms) env)
          (%scan-sequence file (cdr forms) env)
        ) ;append
      ) ;if
    ) ;define

    (define (%scan-lambda file form env)
      (if (and (pair? (cdr form)) (pair? (cddr form)))
        (let ((formals (%scan-formals (cadr form) form env)))
          (if formals
            (append
              (if (eq? (car form) 'lambda*)
                (%scan-sequence file (%default-expressions (cadr form)) (car formals))
                '()
              ) ;if
              (%scan-body file (cddr form) (car formals))
              (%unused-warnings file (cadr formals))
            ) ;append
            '()
          ) ;if
        ) ;let
        '()
      ) ;if
    ) ;define

    (define (%scan-let file form env kind)
      (let* ((rest (cdr form))
             (named? (and (eq? kind 'let) (pair? rest) (symbol? (car rest))))
             (name (and named? (car rest)))
             (bindings (if named? (cadr rest) (car rest)))
             (body (if named? (cddr rest) (cdr rest)))
             (names (map %binding-name bindings))
             (candidates (map (lambda (n) (%candidate n form)) names))
             (binding-env
               (append (map (lambda (n c) (%entry n c)) names candidates) env)
             ) ;binding-env
             (loop-candidate (and name (%candidate name form)))
             (body-env (if name (cons (%entry name loop-candidate) binding-env) binding-env))
             (initial-env (if (eq? kind 'letrec) binding-env env))
             (initials (%scan-sequence file (map %binding-expression bindings) initial-env))
            ) ;
        (if (eq? kind 'let*)
          (let loop
            ((rest bindings) (current env) (acc '()) (locals '()))
            (if (null? rest)
              (append acc
                (%scan-body file body current)
                (%unused-warnings file (reverse locals))
              ) ;append
              (let* ((binding (car rest))
                     (name (%binding-name binding))
                     (candidate (%candidate name form))
                     (result (%scan-expression file (%binding-expression binding) current))
                    ) ;
                (loop (cdr rest)
                  (cons (%entry name candidate) current)
                  (append acc result)
                  (cons candidate locals)
                ) ;loop
              ) ;let*
            ) ;if
          ) ;let
          (append initials
            (%scan-body file body body-env)
            (%unused-warnings file
              (append (if loop-candidate (list loop-candidate) '()) candidates)
            ) ;%unused-warnings
          ) ;append
        ) ;if
      ) ;let*
    ) ;define

    (define (%scan-function-definition file form env)
      (let* ((target (cadr form))
             (name (car target))
             (params (cdr target))
             (scope
               (%scan-formals params form (cons (%entry name (%lookup name env)) env))
             ) ;scope
            ) ;
        (if scope
          (let ((defaults
                  (if (eq? (car form) 'define*)
                    (map cadr (filter (lambda (p) (and (pair? p) (pair? (cdr p)))) params))
                    '()
                  ) ;if
                ) ;defaults
               ) ;
            (append (%scan-sequence file defaults (car scope))
              (%scan-body file (cddr form) (car scope))
              (%unused-warnings file (cadr scope))
            ) ;append
          ) ;let
          '()
        ) ;if
      ) ;let*
    ) ;define

    (define (%scan-expression file form env)
      (cond
       ((symbol? form)
        (let ((candidate (%lookup form env)))
          (when (vector? candidate)
            (vector-set! candidate 1 (+ 1 (vector-ref candidate 1)))
          ) ;when
          '()
        ) ;let
       ) ;
       ((not (pair? form)) '())
       ((eq? (car form) 'quote) '())
       ((eq? (car form) 'quasiquote)
        (if (pair? (cdr form)) (%scan-quasiquote file form env) '())
       ) ;
       ((memq (car form)
          '(eval define-syntax define-macro let-syntax letrec-syntax
             syntax-rules syntax-case)
        ) ;memq
        (%mark-unknown! env)
        '()
       ) ;
       ((memq (car form) '(lambda lambda*)) (%scan-lambda file form env))
       ((eq? (car form) 'letrec*)
        (if (and (pair? (cdr form)) (pair? (cddr form)))
          (%scan-let file form env 'letrec)
          '()
        ) ;if
       ) ;
       ((memq (car form) '(let letrec))
        (if (pair? (cdr form)) (%scan-let file form env (car form)) '())
       ) ;
       ((eq? (car form) 'let*)
        (if (and (pair? (cdr form)) (pair? (cddr form)))
          (%scan-let file form env 'let*)
          '()
        ) ;if
       ) ;
       ((memq (car form) '(define define*))
        (if (and (pair? (cdr form)) (pair? (cadr form)) (pair? (cddr form)))
          (%scan-function-definition file form env)
          (%scan-sequence file (if (pair? (cddr form)) (cddr form) '()) env)
        ) ;if
       ) ;
       ((memq (car form)
          '(define-record-type define*-record-type import export define-library)
        ) ;memq
        '()
       ) ;
       ((eq? (car form) 'set!)
        (if (and (pair? (cdr form)) (pair? (cddr form)))
          (%scan-expression file (caddr form) env)
          '()
        ) ;if
       ) ;
       ((memq (car form) '(let-values let*-values do receive case-lambda))
        (%mark-unknown! env)
        '()
       ) ;
       ((eq? (car form) 'case)
        (if (and (pair? (cdr form)) (pair? (cddr form)))
          (append (%scan-expression file (cadr form) env)
            (apply append
              (map
                (lambda (clause) (if (pair? clause) (%scan-sequence file (cdr clause) env) '()))
                (cddr form)
              ) ;map
            ) ;apply
          ) ;append
          '()
        ) ;if
       ) ;
       ((memq (car form) %syntax-names) (%scan-sequence file (cdr form) env))
       (else (%scan-sequence file form env))
      ) ;cond
    ) ;define

    (define (%top-level-body forms)
      (let loop
        ((rest forms))
        (cond ((null? rest) '())
              ((and (pair? (car rest)) (eq? (caar rest) 'define-library)) (cddr (car rest)))
              (else (loop (cdr rest)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%scan-unused-binding file)
      (let* ((forms (read-all-forms file))
             (info (parse-library-file file))
             (body (if info (%top-level-body forms) forms))
             (names (apply append (map %definition-names body)))
             (env (map (lambda (name) (%entry name #f)) names))
            ) ;
        (%scan-sequence file body env)
      ) ;let*
    ) ;define
  ) ;begin
) ;define-library
