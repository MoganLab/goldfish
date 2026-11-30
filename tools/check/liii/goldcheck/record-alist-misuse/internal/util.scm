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
  (import (scheme base) (liii goldcheck unbound-identifier internal bindings))
  (export %record-definition? %record-metadata-in %metadata-constructors
    %metadata-accessors %metadata-binding-names %unique-append %definition-name
    %definition-names %duplicate-names %append-unique %scope-assignment-names
    %direct-record-constructor? %record-value? %without-name %quoted-alist?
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
        (memq (car form) '(define define*))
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

    (define (%scope-assignments form)
      (cond ((not (pair? form)) '())
            ((memq (car form)
               '(quote quasiquote lambda case-lambda let let* letrec letrec*
                  named-let receive define-syntax define-macro)
             ) ;memq
             '()
            ) ;
            ((and (memq (car form) '(define define*)) (pair? (cdr form)) (pair? (cadr form)))
             '()
            ) ;
            ((and (eq? (car form) 'set!) (pair? (cdr form)) (symbol? (cadr form)))
             (append (list (cadr form)) (%scope-assignments (cddr form)))
            ) ;
            (else (append (%scope-assignments (car form)) (%scope-assignments (cdr form))))
      ) ;cond
    ) ;define

    (define (%scope-assignment-names forms)
      (if (null? forms)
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
