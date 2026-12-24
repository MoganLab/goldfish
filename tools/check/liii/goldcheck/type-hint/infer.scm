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


(define-library (liii goldcheck type-hint infer)
  (import (scheme base)
    (scheme file)
    (liii base)
    (liii list)
    (liii string)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint util)
    (liii goldcheck type-hint hint-data)
    (liii goldcheck type-hint narrow)
    (liii goldcheck type-hint env)
    (liii goldcheck type-hint compat)
    (liii goldcheck type-hint value)
    (liii goldcheck type-hint type)
  ) ;import
  (export check-infer check-file-infer walk-bodies)
  (begin

    (define (let-bindings bindings env locals sequential?)
      (let loop
        ((bs bindings) (acc locals))
        (if (null? bs)
          acc
          (let* ((b (car bs))
                 (name (and (pair? b) (symbol? (car b)) (car b)))
                 (value (and (pair? (cdr b)) (cadr b)))
                 (base (if sequential? acc locals))
                 (type (and name (infer-type value env base)))
                ) ;
            (loop (cdr bs) (if (and name type) (cons (cons name type) acc) acc))
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (walk-when-unless rel expr env locals acc head)
      (let* ((test (cadr expr))
             (body (cddr expr))
             (acc1 (walk rel test env locals acc))
             (locals1 (if (eq? head 'when) (apply-assumptions locals (test-assumptions test)) locals)
             ) ;locals1
             (exit-only? (and (eq? head 'unless) (unless-exits? body)))
             (locals-after (if exit-only? (apply-assumptions locals (test-assumptions test)) locals1)
             ) ;locals-after
            ) ;
        (cons (walk-body rel body env locals1 acc1) locals-after)
      ) ;let*
    ) ;define

    (define (unless-exits? body)
      (and (pair? body)
        (pair? (car body))
        (memq (car (car body)) '(error exit raise))
      ) ;and
    ) ;define

    (define (walk-let-inits rel bindings env locals acc)
      (let loop
        ((bs bindings) (a acc))
        (cond ((not (pair? bs)) a)
              ((and (pair? (car bs)) (pair? (cdar bs)))
               (loop (cdr bs) (walk rel (cadar bs) env locals a))
              ) ;
              (else (loop (cdr bs) a))
        ) ;cond
      ) ;let
    ) ;define

    (define (walk-let rel expr env locals acc sequential?)
      (let* ((raw (cadr expr))
             (named? (and (symbol? raw) (pair? (cdr expr))))
             (bindings (if named? (caddr expr) raw))
             (body (if named? (cdddr expr) (cddr expr)))
             (acc1 (walk-let-inits rel bindings env locals acc))
             (new-locals (let-bindings bindings env locals sequential?))
            ) ;
        (walk-body rel body env new-locals acc1)
      ) ;let*
    ) ;define

    (define (walk rel expr env locals acc)
      (if (not (pair? expr))
        acc
        (let ((acc1
                (if
                  (and (symbol? (car expr)) (assq (car expr) env) (not (assq (car expr) locals)))
                  (check-call rel expr env locals acc)
                  acc
                ) ;if
              ) ;acc1
             ) ;
          (cond ((eq? (car expr) 'quote) acc1)
                ((eq? (car expr) 'if) (walk-if walk rel expr env locals acc1))
                ((eq? (car expr) 'and) (walk-and walk rel expr env locals acc1))
                ((eq? (car expr) 'cond) (walk-cond walk walk-body rel expr env locals acc1))
                ((memq (car expr) '(when unless))
                 (car (walk-when-unless rel expr env locals acc1 (car expr)))
                ) ;
                ((and (eq? (car expr) 'let) (pair? (cdr expr)) (pair? (cddr expr)))
                 (walk-let rel expr env locals acc #f)
                ) ;
                ((and (eq? (car expr) 'let*) (pair? (cdr expr)) (pair? (cddr expr)))
                 (walk-let rel expr env locals acc #t)
                ) ;
                (else
                  (let loop
                    ((l expr) (a acc1))
                    (if (not (pair? l)) a (loop (cdr l) (walk rel (car l) env locals a)))
                  ) ;let
                ) ;else
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (walk-body rel exprs env locals acc)
      (let loop
        ((l exprs) (ls locals) (a acc))
        (if (not (pair? l))
          a
          (let ((r (walk-expr rel (car l) env ls a)))
            (loop (cdr l) (cdr r) (car r))
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (walk-expr rel e env locals acc)
      (if (and (pair? e) (memq (car e) '(when unless)))
        (walk-when-unless rel e env locals acc (car e))
        (cons (walk rel e env locals acc) locals)
      ) ;if
    ) ;define

    (define (arity-match-sigs sigs nargs)
      (filter
        (lambda (s) (let ((p (signature-parts s))) (and p (= (length (car p)) nargs))))
        sigs
      ) ;filter
    ) ;define

    (define (sig-param-type s idx)
      (let ((p (signature-parts s)))
        (if p (list-ref (car p) (- idx 1)) 'any?)
      ) ;let
    ) ;define

    (define (pos-accept-sigs cands idx ti)
      (filter (lambda (s) (%accepts? (sig-param-type s idx) ti)) cands)
    ) ;define

    (define (call-has-keyword? expr)
      (and (proper-list? (cdr expr))
        (let loop
          ((args (cdr expr)))
          (cond ((null? args) #f)
                ((keyword? (car args)) #t)
                (else (loop (cdr args)))
          ) ;cond
        ) ;let
      ) ;and
    ) ;define

    (define (arg-violation rel line f i expected-type ti arg)
      (list 'type-hint
        rel
        line
        (string-append "argument "
          (number->string i)
          " of "
          (symbol->string f)
          " requires "
          (object->string expected-type)
          ", got "
          (object->string ti)
        ) ;string-append
        arg
      ) ;list
    ) ;define

    (define (check-call rel expr env locals acc)
      (if
        (or (not (proper-list? (cdr expr)))
          (inline-assq-access? expr)
          (call-has-keyword? expr)
        ) ;or
        acc
        (let* ((f (car expr))
               (sigs (cdr (assq f env)))
               (alive (arity-match-sigs sigs (length (cdr expr))))
               (line (form-line expr))
              ) ;
          (let loop
            ((i 1) (args (cdr expr)) (cands alive))
            (if (or (null? args) (null? cands))
              acc
              (let* ((ti (infer-type (car args) env locals))
                     (ok-cands (pos-accept-sigs cands i ti))
                    ) ;
                (if (and ti (not (eq? ti 'unknown)) (null? ok-cands))
                  (cons (arg-violation rel line f i (sig-param-type (car alive) i) ti (car args))
                    acc
                  ) ;cons
                  (loop (+ i 1) (cdr args) (if (null? ok-cands) cands ok-cands))
                ) ;if
              ) ;let*
            ) ;if
          ) ;let
        ) ;let*
      ) ;if
    ) ;define

    (define (walk-bodies orig-rel bodies env acc)
      (let loop
        ((bs bodies) (a acc))
        (if (null? bs) a (loop (cdr bs) (walk-bodies-one orig-rel (car bs) env a)))
      ) ;let
    ) ;define

    (define (walk-bodies-one orig-rel body env acc)
      (walk orig-rel body env '() acc)
    ) ;define

    (define (walk-defines rel ds env acc)
      (let loop
        ((rest ds) (a acc))
        (if (null? rest)
          (reverse a)
          (loop (cdr rest) (walk-bodies rel (def-bodies (car rest)) env a))
        ) ;if
      ) ;let
    ) ;define

    (define (check-infer hint-file)
      "导出函数均有签名时检查全库，否则只检查有签名的函数。"
      (let ((orig (orig-lib-path hint-file)))
        (if (not (and orig (file-exists? orig)))
          '()
          (let ((oinfo (parse-library-file orig)))
            (if (not oinfo)
              '()
              (let* ((env (build-env oinfo hint-file))
                     (defs
                       (if (full-coverage? env oinfo)
                         (lib-defines oinfo)
                         (filter (lambda (d) (assq (def-name d) env)) (lib-defines oinfo))
                       ) ;if
                     ) ;defs
                    ) ;
                (walk-defines (relativize-path orig) defs env '())
              ) ;let*
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%import-env info)
      (let* ((env (build-import-env (lib-imports info)))
             (own-names (map def-name (lib-defines info)))
            ) ;
        (filter
          (lambda (kv) (not (memq (car kv) own-names)))
          env
        ) ;filter
      ) ;let*
    ) ;define

    (define (check-file-infer file)
      (let ((info (cached-library-info file)))
        (if (not info)
          '()
          (let ((name (lib-name info)))
            (if
              (or (and (pair? name) (eq? (car name) 'hint))
                (hint-lib-file name (all-hint-roots))
              ) ;or
              '()
              (walk-defines (relativize-path file) (lib-defines info) (%import-env info) '())
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
