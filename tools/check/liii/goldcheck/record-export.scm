;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

(define-library (liii goldcheck record-export)
  (import (scheme base)
    (scheme file)
    (liii base)
    (liii string)
    (liii goldcheck path)
  ) ;import
  (export check-record-export)
  (begin

    (define (angle-name? x)
      (and (symbol? x)
        (let ((s (symbol->string x)))
          (and (> (string-length s) 2) (string-starts? s "<") (string-ends? s ">"))
        ) ;let
      ) ;and
    ) ;define

    (define (safe-read port)
      (catch #t (lambda () (read port)) (lambda (err-type info) (eof-object)))
    ) ;define

    (define (form-line form . default-line)
      (if (pair? form)
        (or (pair-line-number form) (if (null? default-line) 1 (car default-line)))
        (if (null? default-line) 1 (car default-line))
      ) ;if
    ) ;define

    (define (%violation file line msg)
      (list 'define-record-type file line msg)
    ) ;define

    (define (%export-violation file line name)
      (%violation file
        line
        (string-append "record type '" (symbol->string name) "' should not be exported")
      ) ;%violation
    ) ;define

    (define (%check-rename-syms file line syms acc)
      (if (null? syms)
        acc
        (%check-rename-syms file
          line
          (cdr syms)
          (if (angle-name? (car syms))
            (cons (%export-violation file line (car syms)) acc)
            acc
          ) ;if
        ) ;%check-rename-syms
      ) ;if
    ) ;define

    (define (%check-export-entries file line entries acc)
      (let loop
        ((rest entries) (acc acc))
        (if (null? rest)
          acc
          (let ((e (car rest)))
            (cond
             ((angle-name? e) (loop (cdr rest) (cons (%export-violation file line e) acc)))
             ((and (pair? e) (eq? (car e) 'rename))
              (loop (cdr rest) (%check-rename-syms file line (cdr e) acc))
             ) ;
             (else (loop (cdr rest) acc))
            ) ;cond
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%quoted-form? form)
      (or (eq? (car form) 'quote) (eq? (car form) 'quasiquote))
    ) ;define

    (define (%type-name-violation file line name missing?)
      (%violation file
        line
        (if missing?
          "record type name is missing; expected <xxx> shape"
          (string-append "record type name "
            (object->string name)
            " must use <xxx> shape"
          ) ;string-append
        ) ;if
      ) ;%violation
    ) ;define

    (define (%scan-nested file form acc default-line)
      (if (or (not (pair? form)) (%quoted-form? form))
        acc
        (let ((acc
                (if (memq (car form) '(define-record-type define*-record-type))
                  (let ((missing? (not (pair? (cdr form))))
                        (name (if (pair? (cdr form)) (cadr form) #f))
                       ) ;
                    (if (or missing? (not (angle-name? name)))
                      (cons (%type-name-violation file (form-line form default-line) name missing?)
                        acc
                      ) ;cons
                      acc
                    ) ;if
                  ) ;let
                  acc
                ) ;if
              ) ;acc
             ) ;
          (let loop
            ((rest form) (acc acc))
            (cond ((null? rest) acc)
                  ((pair? rest) (loop (cdr rest) (%scan-nested file (car rest) acc default-line)))
                  (else (%scan-nested file rest acc default-line))
            ) ;cond
          ) ;let
        ) ;let
      ) ;if
    ) ;define

    (define (%quoted-self? name x)
      (and (pair? x)
        (or (eq? (car x) 'quote) (eq? (car x) %reader-quote))
        (pair? (cdr x))
        (null? (cddr x))
        (eq? (cadr x) name)
      ) ;and
    ) ;define

    (define (%placeholder-violation file line name)
      (%violation file
        line
        (string-append "record type '"
          (symbol->string name)
          "' placeholder definition should be removed"
        ) ;string-append
      ) ;%violation
    ) ;define

    (define (%check-begin file body acc default-line)
      (let loop
        ((rest body) (acc acc))
        (cond ((null? rest) acc)
              ((not (pair? rest)) acc)
              (else
                (let* ((form (car rest))
                       (acc
                         (if (and (pair? form)
                               (eq? (car form) 'define)
                               (pair? (cdr form))
                               (angle-name? (cadr form))
                               (pair? (cddr form))
                               (%quoted-self? (cadr form) (caddr form))
                             ) ;and
                           (cons (%placeholder-violation file (form-line form) (cadr form)) acc)
                           acc
                         ) ;if
                       ) ;acc
                      ) ;
                  (loop (cdr rest) (%scan-nested file form acc default-line))
                ) ;let*
              ) ;else
        ) ;cond
      ) ;let
    ) ;define

    (define (%scan-library file form acc default-line)
      (let loop
        ((rest (cddr form)) (acc acc))
        (if (null? rest)
          acc
          (let ((clause (car rest)))
            (cond
             ((and (pair? clause) (eq? (car clause) 'export))
              (loop (cdr rest)
                (%check-export-entries file (form-line clause) (cdr clause) acc)
              ) ;loop
             ) ;
             ((and (pair? clause) (eq? (car clause) 'begin))
              (loop (cdr rest) (%check-begin file (cdr clause) acc default-line))
             ) ;
             (else (loop (cdr rest) (%scan-nested file clause acc default-line)))
            ) ;cond
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%record-export-loop port file acc default-line)
      (let* ((form (safe-read port)) (next-default-line (+ (port-line-number port) 1)))
        (if (eof-object? form)
          (reverse acc)
          (%record-export-loop port
            file
            (if (and (pair? form) (eq? (car form) 'define-library) (pair? (cdr form)))
              (%scan-library file form acc default-line)
              (%scan-nested file form acc default-line)
            ) ;if
            next-default-line
          ) ;%record-export-loop
        ) ;if
      ) ;let*
    ) ;define

    (define (check-record-export file-path)
      (let ((rel (relativize-path file-path)))
        (let ((port (open-input-file file-path)))
          (dynamic-wind (lambda () #f)
            (lambda () (%record-export-loop port rel '() 1))
            (lambda () (close-input-port port))
          ) ;dynamic-wind
        ) ;let
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
