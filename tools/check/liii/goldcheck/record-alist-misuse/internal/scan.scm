;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck record-alist-misuse internal scan)
  (import (scheme base)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck record-alist-misuse internal util)
    (liii goldcheck unbound-identifier internal bindings)
  ) ;import
  (export %scan-record-alist-misuse)
  (begin
    (define (call-operator-shadowed? name shadowed)
      (memq name shadowed)
    ) ;define

    (define (misuse-warning file form message)
      (list 'record-alist-misuse (relativize-path file) (form-line form) message)
    ) ;define

    (define (direct-misuse file form constructors accessors shadowed values)
      (if
        (not (and (pair? form) (symbol? (car form))))
        '()
        (let ((operator (car form)))
          (cond
           ((and (memq operator '(car cdr))
              (not (call-operator-shadowed? operator shadowed))
              (pair? (cdr form))
              (null? (cddr form))
              (%record-value? (cadr form) constructors shadowed values)
            ) ;and
            (list (misuse-warning file
                    form
                    (string-append (symbol->string operator) " applied to a record value")
                  ) ;misuse-warning
            ) ;list
           ) ;
           ((and (memq operator '(assoc assq assv))
              (not (call-operator-shadowed? operator shadowed))
              (pair? (cdr form))
              (pair? (cddr form))
              (null? (cdddr form))
              (%record-value? (caddr form) constructors shadowed values)
            ) ;and
            (list (misuse-warning file
                    form
                    (string-append (symbol->string operator)
                      " applied to a record value as an alist"
                    ) ;string-append
                  ) ;misuse-warning
            ) ;list
           ) ;
           ((and (memq operator accessors)
              (not (call-operator-shadowed? operator shadowed))
              (pair? (cdr form))
              (null? (cddr form))
              (%quoted-alist? (cadr form))
            ) ;and
            (list (misuse-warning file
                    form
                    (string-append (symbol->string operator) " applied to a quoted alist")
                  ) ;misuse-warning
            ) ;list
           ) ;
           (else '())
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (scan-expressions file forms constructors accessors shadowed values)
      (if (not (pair? forms))
        '()
        (append (scan-expression file (car forms) constructors accessors shadowed values)
          (scan-expressions file (cdr forms) constructors accessors shadowed values)
        ) ;append
      ) ;if
    ) ;define

    (define (scan-expression file expr constructors accessors shadowed values)
      (cond ((not (pair? expr)) '())
            ((memq (car expr) ''quasiquote) '())
            ((eq? (car expr) 'lambda)
             (if (and (pair? (cdr expr)) (pair? (cddr expr)))
               (scan-sequence file
                 (cddr expr)
                 constructors
                 accessors
                 (append shadowed (%formals (cadr expr)))
                 '()
               ) ;scan-sequence
               '()
             ) ;if
            ) ;
            ((memq (car expr) '(let let*))
             (scan-let-expression file expr constructors accessors shadowed)
            ) ;
            ((memq (car expr) '(letrec letrec*)) '())
            ((memq (car expr) '(define-record-type define*-record-type)) '())
            (else (append (direct-misuse file expr constructors accessors shadowed values)
                    (scan-expressions file (cdr expr) constructors accessors shadowed values)
                  ) ;append
            ) ;else
      ) ;cond
    ) ;define

    (define (binding-name binding)
      (and (pair? binding) (symbol? (car binding)) (car binding))
    ) ;define

    (define (binding-expression binding)
      (and (pair? binding) (pair? (cdr binding)) (cadr binding))
    ) ;define

    (define (scan-let-initializers file bindings constructors accessors shadowed)
      (if (not (pair? bindings))
        '()
        (append (scan-expression file
                  (binding-expression (car bindings))
                  constructors
                  accessors
                  shadowed
                  '()
                ) ;scan-expression
          (scan-let-initializers file (cdr bindings) constructors accessors shadowed)
        ) ;append
      ) ;if
    ) ;define

    (define (let-record-values bindings constructors shadowed invalid)
      (if (not (pair? bindings))
        '()
        (let* ((binding (car bindings))
               (name (binding-name binding))
               (expr (binding-expression binding))
              ) ;
          (append
            (if (and name
                  (not (memq name invalid))
                  (%direct-record-constructor? expr constructors shadowed)
                ) ;and
              (list (cons name #t))
              '()
            ) ;if
            (let-record-values (cdr bindings) constructors shadowed invalid)
          ) ;append
        ) ;let*
      ) ;if
    ) ;define

    (define (scan-let-expression file form constructors accessors shadowed)
      (let* ((named? (and (eq? (car form) 'let)
                       (pair? (cdr form))
                       (pair? (cddr form))
                       (symbol? (cadr form))
                     ) ;and
             ) ;named?
             (bindings (if named? (caddr form) (cadr form)))
             (body (if named? (cdddr form) (cddr form)))
             (names (map binding-name bindings))
             (scope-names (if named? (cons (cadr form) names) names))
             (invalid (%append-unique (%duplicate-names names) (%scope-assignment-names body))
             ) ;invalid
             (new-shadowed (%append-unique (%append-unique shadowed scope-names)
                             (%scope-assignment-names body)
                           ) ;%append-unique
             ) ;new-shadowed
             (local-values (let-record-values bindings constructors shadowed invalid))
            ) ;
        (if (eq? (car form) 'let*)
          (scan-let-star file bindings body constructors accessors shadowed invalid)
          (append (scan-let-initializers file bindings constructors accessors shadowed)
            (scan-sequence file body constructors accessors new-shadowed local-values)
          ) ;append
        ) ;if
      ) ;let*
    ) ;define

    (define (scan-let-star file bindings body constructors accessors shadowed invalid)
      (let loop
        ((rest bindings) (current-shadowed shadowed) (current-values '()) (acc '()))
        (if (not (pair? rest))
          (append acc
            (scan-sequence file
              body
              constructors
              accessors
              (%append-unique current-shadowed (%scope-assignment-names body))
              current-values
            ) ;scan-sequence
          ) ;append
          (let* ((binding (car rest))
                 (name (binding-name binding))
                 (expr (binding-expression binding))
                 (violations (scan-expression file expr constructors accessors
                               current-shadowed current-values
                             ) ;scan-expression
                 ) ;violations
                 (known (and name
                          (not (memq name invalid))
                          (not (memq name constructors))
                          (not (memq name accessors))
                          (%direct-record-constructor? expr constructors current-shadowed)
                        ) ;and
                 ) ;known
                 (next-values (if name (%without-name name current-values) current-values))
                 (next-values (if known (cons (cons name #t) next-values) next-values))
                ) ;
            (loop (cdr rest)
              (if name (cons name current-shadowed) current-shadowed)
              next-values
              (append acc violations)
            ) ;loop
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (expand-begins forms)
      (if (not (pair? forms))
        '()
        (let ((form (car forms)))
          (if (and (pair? form) (eq? (car form) 'begin))
            (append (expand-begins (cdr form)) (expand-begins (cdr forms)))
            (cons form (expand-begins (cdr forms)))
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (record-name-conflicts metadata)
      (let ((names (%metadata-binding-names metadata)))
        (%append-unique (%duplicate-names names)
          (let loop
            ((rest names) (acc '()))
            (if (not (pair? rest))
              acc
              (loop (cdr rest)
                (if (memq (car rest) '(assoc assq assv car cdr))
                  (%append-unique acc (list (car rest)))
                  acc
                ) ;if
              ) ;loop
            ) ;if
          ) ;let
        ) ;%append-unique
      ) ;let
    ) ;define

    (define (value-definition? form)
      (and (pair? form)
        (memq (car form) '(define define*))
        (pair? (cdr form))
        (symbol? (cadr form))
        (pair? (cddr form))
      ) ;and
    ) ;define

    (define (scan-definition-body file form constructors accessors shadowed)
      (let* ((target (cadr form))
             (params (if (pair? target) (cdr target) '()))
             (body (cddr form))
            ) ;
        (if (and (pair? target) (pair? body))
          (scan-sequence file
            body
            constructors
            accessors
            (append shadowed (%formals params))
            '()
          ) ;scan-sequence
          '()
        ) ;if
      ) ;let*
    ) ;define

    (define (scan-sequence file forms inherited-constructors inherited-accessors
              shadowed initial-values
            ) ;scan-sequence
      (let* ((forms (expand-begins forms))
             (metadata (%record-metadata-in forms))
             (constructors (%unique-append inherited-constructors (%metadata-constructors metadata))
             ) ;constructors
             (accessors (%unique-append inherited-accessors (%metadata-accessors metadata)))
             (local-definitions (%definition-names forms))
             (shadowed (%append-unique (%append-unique (%append-unique shadowed local-definitions)
                                         (%scope-assignment-names forms)
                                       ) ;%append-unique
                         (record-name-conflicts metadata)
                       ) ;%append-unique
             ) ;shadowed
             (invalid
               (%append-unique
                 (%duplicate-names
                   (let loop
                     ((rest forms) (acc '()))
                     (if (not (pair? rest))
                       (reverse acc)
                       (loop (cdr rest) (cons (%definition-name (car rest)) acc))
                     ) ;if
                   ) ;let
                 ) ;%duplicate-names
                 (%scope-assignment-names forms)
               ) ;%append-unique
             ) ;invalid
             (initial-values
               (let loop
                 ((rest initial-values) (acc '()))
                 (if (not (pair? rest))
                   (reverse acc)
                   (if (memq (caar rest) invalid)
                     (loop (cdr rest) acc)
                     (loop (cdr rest) (cons (car rest) acc))
                   ) ;if
                 ) ;if
               ) ;let
             ) ;initial-values
            ) ;
        (let loop
          ((rest forms) (values initial-values) (acc '()))
          (if (not (pair? rest))
            acc
            (let* ((form (car rest))
                   (name (%definition-name form))
                   (value-definition? (value-definition? form))
                   (expr (and value-definition? (caddr form)))
                   (rhs-violations
                     (cond ((%record-definition? form) '())
                           ((and (pair? form)
                              (memq (car form) '(define define*))
                              (pair? (cdr form))
                              (pair? (cadr form))
                              (pair? (cddr form))
                            ) ;and
                            (scan-definition-body file form constructors accessors shadowed)
                           ) ;
                           (value-definition? (scan-expression file expr constructors accessors shadowed values)
                           ) ;value-definition?
                           (else (scan-expression file form constructors accessors shadowed values))
                     ) ;cond
                   ) ;rhs-violations
                   (known (and value-definition?
                            (not (memq name invalid))
                            (not (memq name constructors))
                            (not (memq name accessors))
                            (%direct-record-constructor? expr constructors shadowed)
                          ) ;and
                   ) ;known
                   (next-values (if value-definition? (%without-name name values) values))
                   (next-values (if known (cons (cons name #t) next-values) next-values))
                  ) ;
              (loop (cdr rest) next-values (append acc rhs-violations))
            ) ;let*
          ) ;if
        ) ;let
      ) ;let*
    ) ;define

    (define (%scan-record-alist-misuse file)
      (let ((forms (read-all-forms file)))
        (let loop
          ((rest forms) (plain-forms '()) (acc '()))
          (if (not (pair? rest))
            (append acc (scan-sequence file (reverse plain-forms) '() '() '() '()))
            (let ((form (car rest)))
              (if (and (pair? form) (eq? (car form) 'define-library))
                (loop (cdr rest)
                  '()
                  (append acc
                    (scan-sequence file (reverse plain-forms) '() '() '() '())
                    (scan-sequence file (cddr form) '() '() '() '())
                  ) ;append
                ) ;loop
                (loop (cdr rest) (cons form plain-forms) acc)
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
