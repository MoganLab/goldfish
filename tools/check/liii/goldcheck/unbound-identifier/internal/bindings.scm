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
  (export %definition-names %formals)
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

    (define (field-names clause)
      (if (and (list? clause) (pair? clause))
        (let ((names (cdr clause)))
          (cond
           ((and (eq? (car clause) 'fields) (pair? names) (pair? (car names)))
            (apply append (map field-names names))
           ) ;
           ((and (pair? names) (symbol? (car names)))
            (cons (car names)
              (if (and (pair? (cdr names)) (symbol? (cadr names))) (list (cadr names)) '())
            ) ;cons
           ) ;
           (else '())
          ) ;cond
        ) ;let
        '()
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
       ((and (memq (car form) '(define-record-type define*-record-type))
          (>= (length form) 4)
          (symbol? (cadr form))
          (pair? (caddr form))
          (symbol? (car (caddr form)))
          (symbol? (cadddr form))
        ) ;and
        (append (list (car (caddr form)) (cadddr form))
          (apply append (map field-names (cddddr form)))
        ) ;append
       ) ;
       (else '())
      ) ;cond
    ) ;define
  ) ;begin
) ;define-library
