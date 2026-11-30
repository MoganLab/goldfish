;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck unbound-identifier internal check)
  (import (scheme base)
    (liii goldcheck analysis)
    (liii goldcheck unbound-identifier internal scope)
    (liii goldcheck type-hint env)
    (liii goldcheck type-hint parse)
  ) ;import
  (export %check-unbound-identifier)
  (begin

    (define (library-body forms info)
      (if (not info)
        forms
        (let loop
          ((xs forms))
          (cond ((null? xs) '())
                ((and (pair? (car xs)) (eq? (caar xs) 'define-library)) (cddr (car xs)))
                (else (loop (cdr xs)))
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (import-env clauses roots)
      (let loop
        ((xs clauses) (env '()))
        (if (null? xs)
          env
          (let ((mapping (normalize-import-mapping (car xs) roots)))
            (if (or (not (pair? mapping)) (eq? (car mapping) 'indeterminate))
              #f
              (loop (cdr xs) (append (map car mapping) env))
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%check-unbound-identifier file . maybe-roots)
      (let* ((forms (read-all-forms file))
             (info (parse-library-file file))
             (roots (if (null? maybe-roots) (all-hint-roots) (car maybe-roots)))
             (clauses
               (if info
                 (lib-import-clauses info)
                 (apply append
                   (map
                     (lambda (x) (if (and (pair? x) (eq? (car x) 'import)) (cdr x) '()))
                     forms
                   ) ;map
                 ) ;apply
               ) ;if
             ) ;clauses
             (env (import-env clauses roots))
            ) ;
        (if env (%scan-body file (library-body forms info) env) '())
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
