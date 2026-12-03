;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck record-alist-misuse internal util)
  (import (scheme base)
    (only (liii goldcheck unbound-identifier internal bindings)
      %record-type-metadata
      %formals
    ) ;only
  ) ;import
  (export %record-definition? %record-metadata-in %metadata-constructors
    %metadata-accessors %metadata-binding-names %unique-append %definition-name
    %definition-names %duplicate-names %append-unique %scope-assignment-names
    %direct-record-constructor? %record-value? %without-name %quoted-alist?
    %let-parts %drop-values %literal-syntax? %branch-expressions
  ) ;export
  (begin
    (define (%record-definition? form)
      (and (pair? form) (memq (car form) '(define-record-type define*-record-type)))
    ) ;define

    (define (%record-metadata-in forms)
      (if (not (pair? forms))
        '()
        (let ((form (car forms)))
          (append
            (if (%record-definition? form)
              (let ((metadata (%record-type-metadata form)))
                (if metadata (list metadata) '())
              ) ;let
              (if (and (pair? form) (eq? (car form) 'begin))
                (%record-metadata-in (cdr form))
                '()
              ) ;if
            ) ;if
            (%record-metadata-in (cdr forms))
          ) ;append
        ) ;let
      ) ;if
    ) ;define

    (define (%metadata-constructors metadata)
      (if (null? metadata)
        '()
        (cons (caar metadata) (%metadata-constructors (cdr metadata)))
      ) ;if
    ) ;define

    (define (%metadata-accessors metadata)
      (if (null? metadata)
        '()
        (append (list-ref (car metadata) 2) (%metadata-accessors (cdr metadata)))
      ) ;if
    ) ;define

    (define (%metadata-binding-names metadata)
      (if (null? metadata)
        '()
        (append (list (caar metadata) (cadar metadata))
          (append (list-ref (car metadata) 2)
            (append (list-ref (car metadata) 3) (%metadata-binding-names (cdr metadata)))
          ) ;append
        ) ;append
      ) ;if
    ) ;define

    (define (%unique-append xs ys)
      (if (null? ys)
        xs
        (%unique-append
          (if (memq (car ys) xs) xs (append xs (list (car ys))))
          (cdr ys)
        ) ;%unique-append
      ) ;if
    ) ;define

    (define (%definition-name form)
      (and (pair? form)
        (memq (car form) '(define define* define-syntax define-macro))
        (pair? (cdr form))
        (let ((target (cadr form)))
          (if (pair? target) (car target) target)
        ) ;let
      ) ;and
    ) ;define

    (define (%definition-names forms)
      (if (not (pair? forms))
        '()
        (let ((form (car forms)))
          (%unique-append
            (if (and (pair? form) (eq? (car form) 'begin))
              (%definition-names (cdr form))
              (let ((name (%definition-name form)))
                (if (symbol? name) (list name) '())
              ) ;let
            ) ;if
            (%definition-names (cdr forms))
          ) ;%unique-append
        ) ;let
      ) ;if
    ) ;define

    (define (%duplicate-names names)
      (let loop
        ((rest names) (seen '()) (dups '()))
        (if (null? rest)
          dups
          (loop (cdr rest)
            (cons (car rest) seen)
            (if (memq (car rest) seen) (%unique-append dups (list (car rest))) dups)
          ) ;loop
        ) ;if
      ) ;let
    ) ;define

    (define (%append-unique xs ys)
      (if (null? ys)
        xs
        (%append-unique (if (memq (car ys) xs) xs (cons (car ys) xs)) (cdr ys))
      ) ;if
    ) ;define

    (define (%literal-syntax? name)
      (memq name
        '(quote quasiquote syntax quasisyntax syntax-rules syntax-case
           define-syntax define-macro let-syntax letrec-syntax import export)
      ) ;memq
    ) ;define

    ;; Return (loop-name bindings body) only for ordinary binding lists.
    (define (%let-parts form)
      (and (list? form)
        (pair? (cdr form))
        (let* ((named (and (eq? (car form) 'let) (symbol? (cadr form)) (cadr form)))
               (tail (if named (cddr form) (cdr form)))
              ) ;
          (and (pair? tail)
            (pair? (cdr tail))
            (list? (car tail))
            (let loop
              ((bs (car tail)))
              (or (null? bs)
                (and (list? (car bs))
                  (= (length (car bs)) 2)
                  (symbol? (caar bs))
                  (loop (cdr bs))
                ) ;and
              ) ;or
            ) ;let
            (list named (car tail) (cdr tail))
          ) ;and
        ) ;let*
      ) ;and
    ) ;define

    (define (without-bound names bound)
      (cond ((null? names) '())
            ((memq (car names) bound) (without-bound (cdr names) bound))
            (else (cons (car names) (without-bound (cdr names) bound)))
      ) ;cond
    ) ;define

    (define (%drop-values values names)
      (if (null? names)
        values
        (%drop-values (%without-name (car names) values) (cdr names))
      ) ;if
    ) ;define

    (define (let-writes kind parts)
      (let* ((bindings (cadr parts))
             (names (map car bindings))
             (locals (cons (car parts) names))
             (body-writes (without-bound (%scope-assignment-names (caddr parts)) locals))
             (recursive? (memq kind '(letrec letrec*)))
            ) ;
        (let loop
          ((rest bindings) (bound (if recursive? names '())) (writes body-writes))
          (if (null? rest)
            writes
            (loop (cdr rest)
              (if (eq? kind 'let*) (cons (caar rest) bound) bound)
              (append (without-bound (%scope-assignments (cadar rest)) bound) writes)
            ) ;loop
          ) ;if
        ) ;let
      ) ;let*
    ) ;define

    (define (%branch-expressions form)
      (let* ((case? (eq? (car form) 'case))
             (tail (cdr form))
             (clauses (if (and case? (pair? tail)) (cdr tail) tail))
            ) ;
        (append (if (and case? (pair? tail)) (list (car tail)) '())
          (let loop
            ((rest clauses))
            (if (not (pair? rest))
              '()
              (let ((clause (car rest)))
                (append
                  (cond
                   ((not (and (pair? clause) (list? clause))) '())
                   (case? (cdr clause))
                   (else clause)
                  ) ;cond
                  (loop (cdr rest))
                ) ;append
              ) ;let
            ) ;if
          ) ;let
        ) ;append
      ) ;let*
    ) ;define

    (define (%scope-assignments form)
      (cond ((not (pair? form)) '())
            ((%literal-syntax? (car form)) '())
            ((memq (car form) '(cond case))
             (%scope-assignment-names (%branch-expressions form))
            ) ;
            ((memq (car form) '(let let* letrec letrec*))
             (let ((parts (%let-parts form)))
               (if parts (let-writes (car form) parts) '())
             ) ;let
            ) ;
            ((and (memq (car form) '(lambda lambda*)) (pair? (cdr form)))
             (without-bound (%scope-assignment-names (cddr form))
               (or (%formals (cadr form)) '())
             ) ;without-bound
            ) ;
            ((and (memq (car form) '(define define*)) (pair? (cdr form)) (pair? (cadr form)))
             (without-bound (%scope-assignment-names (cddr form))
               (or (%formals (cdadr form)) '())
             ) ;without-bound
            ) ;
            ((and (eq? (car form) 'set!) (pair? (cdr form)) (symbol? (cadr form)))
             (append (list (cadr form)) (%scope-assignment-names (cddr form)))
            ) ;
            (else (%scope-assignment-names form))
      ) ;cond
    ) ;define

    (define (%scope-assignment-names forms)
      (if (not (pair? forms))
        '()
        (append (%scope-assignments (car forms)) (%scope-assignment-names (cdr forms)))
      ) ;if
    ) ;define

    (define (%direct-record-constructor? expr constructors shadowed)
      (and (pair? expr)
        (symbol? (car expr))
        (memq (car expr) constructors)
        (not (memq (car expr) shadowed))
      ) ;and
    ) ;define

    (define (%record-value? expr constructors shadowed values)
      (or (and (symbol? expr) (assq expr values))
        (%direct-record-constructor? expr constructors shadowed)
      ) ;or
    ) ;define

    (define (%without-name name env)
      (if (null? env)
        '()
        (if (eq? name (caar env))
          (%without-name name (cdr env))
          (cons (car env) (%without-name name (cdr env)))
        ) ;if
      ) ;if
    ) ;define

    (define (%alist-entries? entries)
      (cond ((null? entries) #f)
            ((not (pair? entries)) #f)
            ((not (pair? (car entries))) #f)
            ((null? (cdr entries)) #t)
            (else (%alist-entries? (cdr entries)))
      ) ;cond
    ) ;define

    (define (%quoted-alist? expr)
      (and (pair? expr)
        (eq? (car expr) 'quote)
        (pair? (cdr expr))
        (null? (cddr expr))
        (%alist-entries? (cadr expr))
      ) ;and
    ) ;define
  ) ;begin
) ;define-library
