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


(define-library (liii goldcheck type-hint type)
  (import (scheme base)
    (liii base)
    (liii list)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint hint-data)
    (liii goldcheck type-hint compat)
    (liii goldcheck type-hint value)
  ) ;import
  (export infer-type call-return-type call-args-ok? inline-assq-access?)
  (begin

    (define (call-return-type sigs expr env locals)
      (let ((survivors (filter (lambda (s) (call-args-ok? s expr env locals)) sigs)))
        (if (null? survivors)
          #f
          (same-return-type
            (map
              (lambda (s) (let ((p (signature-parts s))) (if p (cadr p) #f)))
              survivors
            ) ;map
          ) ;same-return-type
        ) ;if
      ) ;let
    ) ;define

    (define (same-return-type rets)
      (let loop
        ((rs rets))
        (cond ((null? rs) (car rets))
              ((not (equal? (car rs) (car rets))) #f)
              (else (loop (cdr rs)))
        ) ;cond
      ) ;let
    ) ;define

    (define %accessors '(car cdr caar cadr cdar cddr caddr cdddr cadddr))

    (define (inline-assq-access? expr)
      (and (pair? expr)
        (memq (car expr) %accessors)
        (pair? (cdr expr))
        (pair? (cadr expr))
        (memq (car (cadr expr)) '(assq assoc))
        #t
      ) ;and
    ) ;define

    (define (infer-type expr env locals)
      (cond ((eq? expr #f) #f)
            ((inline-assq-access? expr) #f)
            ((integer? expr) 'integer?)
            ((number? expr) 'number?)
            ((string? expr) 'string?)
            ((boolean? expr) 'boolean?)
            ((char? expr) 'char?)
            ((symbol? expr) (let ((local (assq expr locals))) (if local (cdr local) #f)))
            ((and (pair? expr) (quote-marker? (car expr)) (pair? (cdr expr)))
             (let ((x (cadr expr)))
               (cond ((symbol? x) 'symbol?)
                     ((null? x) 'null?)
                     ((integer? x) 'integer?)
                     (else #f)
               ) ;cond
             ) ;let
            ) ;
            ((and (pair? expr) (eq? (car expr) 'cond))
             (infer-cond infer-type expr env locals)
            ) ;
            ((and (pair? expr) (symbol? (car expr)))
             (let ((local (assq expr locals)))
               (if local
                 (cdr local)
                 (let ((sigs (assq (car expr) env)))
                   (if (not sigs) #f (call-return-type (cdr sigs) expr env locals))
                 ) ;let
               ) ;if
             ) ;let
            ) ;
            (else #f)
      ) ;cond
    ) ;define

    (define (call-args-ok? sig expr env locals)
      (let ((p (signature-parts sig)))
        (and p
          (proper-list? (cdr expr))
          (= (length (car p)) (length (cdr expr)))
          (let loop
            ((params (car p)) (args (cdr expr)))
            (cond ((null? params) #t)
                  ((%accepts? (car params) (infer-type (car args) env locals))
                   (loop (cdr params) (cdr args))
                  ) ;
                  (else #f)
            ) ;cond
          ) ;let
        ) ;and
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
