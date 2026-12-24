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
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;


(define-library (liii goldcheck type-hint narrow)
  (import (scheme base) (liii base) (liii list))
  (export narrow-type narrow-locals test-assumptions apply-assumptions walk-if
    walk-and walk-cond
  ) ;export
  (begin

    (define %type-predicates
      '(string? pair? list? null? integer? number? real? rational? symbol? char?
         vector? procedure? boolean? exact? inexact?)
    ) ;define

    (define (subtype? sub sup)
      (or (eq? sub sup)
        (and (memq sub '(integer? rational? real?)) (eq? sup 'number?))
        (and (memq sub '(null? pair?)) (eq? sup 'list?))
      ) ;or
    ) ;define

    (define (narrow-type t pred)
      (cond ((not t) t)
            ((and (pair? t) (eq? (car t) 'or))
             (let ((members (filter (lambda (m) (not (eq? m #f))) (cdr t))))
               (cond ((null? members) t)
                     ((eq? pred 'truthy) (if (null? (cdr members)) (car members) (cons 'or members)))
                     ((any (lambda (m) (subtype? pred m)) members) pred)
                     (else t)
               ) ;cond
             ) ;let
            ) ;
            ((and (symbol? t) (subtype? t pred)) pred)
            (else t)
      ) ;cond
    ) ;define

    (define (narrow-locals locals name pred)
      (if (not (and name (symbol? name)))
        locals
        (let loop
          ((ls locals))
          (cond ((null? ls) '())
                ((eq? (caar ls) name)
                 (let ((nt (narrow-type (cdar ls) pred)))
                   (if (eq? nt (cdar ls)) ls (cons (cons name nt) (cdr ls)))
                 ) ;let
                ) ;
                (else
                  (let ((tail (loop (cdr ls))))
                    (if (eq? tail (cdr ls)) ls (cons (car ls) tail))
                  ) ;let
                ) ;else
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (test-assumptions test)
      (cond
       ((and (pair? test) (eq? (car test) 'and))
        (apply append (map test-assumptions (cdr test)))
       ) ;
       ((and (pair? test) (eq? (car test) 'or)) '())
       ((and (pair? test) (eq? (car test) 'not)) '())
       ((symbol? test) (list (cons test 'truthy)))
       ((and (pair? test) (symbol? (car test)) (memq (car test) %type-predicates))
        (if (and (pair? (cdr test)) (symbol? (cadr test)))
          (list (cons (cadr test) (car test)))
          '()
        ) ;if
       ) ;
       (else '())
      ) ;cond
    ) ;define

    (define (apply-assumptions locals assumps)
      (if (null? assumps)
        locals
        (apply-assumptions (narrow-locals locals (caar assumps) (cdar assumps))
          (cdr assumps)
        ) ;apply-assumptions
      ) ;if
    ) ;define

    (define (walk-if walk rel expr env locals acc)
      (let* ((test (cadr expr))
             (then-expr (caddr expr))
             (else-expr (if (> (length expr) 3) (cadddr expr) #f))
             (acc1
               (if (and (pair? test) (eq? (car test) 'and))
                 (walk-and walk rel test env locals acc)
                 (walk rel test env locals acc)
               ) ;if
             ) ;acc1
             (locals-t (apply-assumptions locals (test-assumptions test)))
             (locals-e
               (if (and (pair? test)
                     (eq? (car test) 'not)
                     (pair? (cdr test))
                     (symbol? (cadr test))
                   ) ;and
                 (apply-assumptions locals (list (cons (cadr test) 'truthy)))
                 (if
                   (and (pair? test)
                     (eq? (car test) 'not)
                     (pair? (cdr test))
                     (pair? (cadr test))
                     (eq? (car (cadr test)) 'and)
                   ) ;and
                   (apply-assumptions locals (test-assumptions (cadr test)))
                   locals
                 ) ;if
               ) ;if
             ) ;locals-e
            ) ;
        (let ((acc2 (walk rel then-expr env locals-t acc1)))
          (if else-expr (walk rel else-expr env locals-e acc2) acc2)
        ) ;let
      ) ;let*
    ) ;define

    (define (walk-and walk rel expr env locals acc)
      (let loop
        ((ops (cdr expr)) (locals locals) (a acc))
        (if (null? ops)
          a
          (let* ((op (car ops))
                 (a1 (walk rel op env locals a))
                 (locals1 (apply-assumptions locals (test-assumptions op)))
                ) ;
            (loop (cdr ops) locals1 a1)
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (walk-cond walk walk-body rel expr env locals acc)
      (let loop
        ((clauses (cdr expr)) (a acc))
        (if (null? clauses)
          a
          (let* ((clause (car clauses))
                 (test (car clause))
                 (body (cdr clause))
                 (a1 (walk rel test env locals a))
                 (locals1 (apply-assumptions locals (test-assumptions test)))
                ) ;
            (loop (cdr clauses) (walk-body rel body env locals1 a1))
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
