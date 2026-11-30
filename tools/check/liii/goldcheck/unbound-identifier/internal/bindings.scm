;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck unbound-identifier internal bindings)
  (import (scheme base))
  (export %definition-names %formals %record-type-metadata)
  (begin
    (define (%formals form)
      (cond ((symbol? form) (list form))
            ((null? form) '())
            ((pair? form)
             (let loop
               ((xs form) (acc '()))
               (cond ((null? xs) (reverse acc))
                     ((symbol? xs) (reverse (cons xs acc)))
                     ((pair? xs)
                      (let ((formal (car xs)))
                        (loop (cdr xs)
                          (cons
                            (if (and (pair? formal) (symbol? (car formal))) (car formal) formal)
                            acc
                          ) ;cons
                        ) ;loop
                      ) ;let
                     ) ;
                     (else #f)
               ) ;cond
             ) ;let
            ) ;
            (else #f)
      ) ;cond
    ) ;define

    (define (%record-field-metadata clause)
      (if (and (list? clause) (pair? clause))
        (let ((names (cdr clause)))
          (cond
           ((and (eq? (car clause) 'fields) (pair? names) (pair? (car names)))
            (apply append (map %record-field-metadata names))
           ) ;
           ((and (pair? names) (symbol? (car names)))
            (list
              (list (car names) (if (pair? (cdr names)) (cadr names) #f))
            ) ;list
           ) ;
           (else '())
          ) ;cond
        ) ;let
        '()
      ) ;if
    ) ;define

    (define (%record-field-modifiers fields)
      (if (null? fields)
        '()
        (append (if (symbol? (cadar fields)) (list (cadar fields)) '())
          (%record-field-modifiers (cdr fields))
        ) ;append
      ) ;if
    ) ;define

    (define (%record-field-names fields)
      (if (null? fields)
        '()
        (append (if (symbol? (cadar fields))
                  (list (caar fields) (cadar fields))
                  (list (caar fields))
                ) ;if
          (%record-field-names (cdr fields))
        ) ;append
      ) ;if
    ) ;define

    (define (%record-type-metadata form)
      (if
        (and (list? form)
          (pair? form)
          (memq (car form) '(define-record-type define*-record-type))
          (>= (length form) 4)
          (symbol? (cadr form))
          (pair? (caddr form))
          (symbol? (car (caddr form)))
          (symbol? (cadddr form))
        ) ;and
        (let* ((fields (apply append (map %record-field-metadata (cddddr form))))
               (accessors (map car fields))
               (modifiers (%record-field-modifiers fields))
               (field-names (%record-field-names fields))
              ) ;
          (list (car (caddr form)) (cadddr form) accessors modifiers field-names)
        ) ;let*
        #f
      ) ;if
    ) ;define

    (define (%definition-names form)
      (cond
       ((not (and (list? form) (pair? form) (pair? (cdr form)))) '())
       ((eq? (car form) 'begin) (apply append (map %definition-names (cdr form))))
       ((memq (car form) '(define define*))
        (let* ((target (cadr form)) (name (if (pair? target) (car target) target)))
          (if (symbol? name) (list name) '())
        ) ;let*
       ) ;
       ((%record-type-metadata form)
        (let ((metadata (%record-type-metadata form)))
          (append (list (car metadata) (cadr metadata)) (list-ref metadata 4))
        ) ;let
       ) ;
       (else '())
      ) ;cond
    ) ;define
  ) ;begin
) ;define-library
