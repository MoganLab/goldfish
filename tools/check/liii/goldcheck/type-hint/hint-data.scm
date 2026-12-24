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


(define-library (liii goldcheck type-hint hint-data)
  (import (scheme base)
    (scheme file)
    (liii base)
    (liii list)
    (liii os)
    (liii path)
    (liii string)
    (liii gfproject config)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint util)
  ) ;import
  (export quote-marker? query-func-name expected-lib-name orig-lib-path
    library-source-roots hint-var-defs signature-value query-define
    registered-entries type-ok? signature-parts signature-ok? signature-arity
    find-def find-repo-root
  ) ;export
  (begin

    (define library-source-roots '("r7rs" "goldfish" "library"))

    (define (quote-marker? x)
      (eq? x 'quote)
    ) ;define

    (define (query-func-name lib-name-syms)
      (let ((orig
              (if (and (pair? lib-name-syms) (eq? (car lib-name-syms) 'hint))
                (cdr lib-name-syms)
                lib-name-syms
              ) ;if
            ) ;orig
           ) ;
        (string->symbol (string-append "hint-" (join-strings (map symbol->string orig) "/"))
        ) ;string->symbol
      ) ;let
    ) ;define

    (define (hint-tail-comps comps)
      (let loop
        ((pre '()) (rest comps))
        (cond ((null? rest) #f)
              ((string=? (car rest) "hint") (cons (reverse pre) (cdr rest)))
              (else (loop (cons (car rest) pre) (cdr rest)))
        ) ;cond
      ) ;let
    ) ;define

    (define (expected-lib-name hint-path)
      (let ((r (hint-tail-comps (split-slash (normalize-sep hint-path)))))
        (if r (cons 'hint (map string->symbol (map strip-scm (cdr r)))) #f)
      ) ;let
    ) ;define

    (define (orig-lib-candidates r)
      (let* ((tail (cdr r))
             (pre (car r))
             (base-prefix
               (if (null? pre) '() (reverse (cdr (reverse pre))))
             ) ;base-prefix
             (same-layer (join-strings (append pre tail) "/"))
             (rooted
               (map
                 (lambda (root) (join-strings (append base-prefix (list root) tail) "/"))
                 library-source-roots
               ) ;map
             ) ;rooted
             (rel-rooted
               (map
                 (lambda (root) (join-strings (append (list root) tail) "/"))
                 library-source-roots
               ) ;map
             ) ;rel-rooted
            ) ;
        (dedup (cons same-layer (append rooted rel-rooted)))
      ) ;let*
    ) ;define

    (define (find-repo-root)
      (let ((root (gfproject-root)))
        (if (and root (string? root) (not (string=? root "")))
          root
          (let loop
            ((dir (getcwd)))
            (if
              (and (path-dir? (path (path-join dir "goldfish")))
                (path-file? (path (path-join dir "gf_check.json")))
              ) ;and
              dir
              (let ((parent (path->string (path-parent (path dir)))))
                (if (or (string=? parent dir) (string=? parent "/")) #f (loop parent))
              ) ;let
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (candidate-exists? p)
      (or (file-exists? p)
        (let ((root (find-repo-root)))
          (and root (file-exists? (string-append root "/" p)))
        ) ;let
      ) ;or
    ) ;define

    (define (orig-lib-path hint-path)
      (let ((r (hint-tail-comps (split-slash (normalize-sep hint-path)))))
        (if r
          (let ((candidates (orig-lib-candidates r)))
            (let loop
              ((cs candidates))
              (if (null? cs)
                (car candidates)
                (if (candidate-exists? (car cs)) (car cs) (loop (cdr cs)))
              ) ;if
            ) ;let
          ) ;let
          #f
        ) ;if
      ) ;let
    ) ;define

    (define (hint-var-defs info)
      (filter
        (lambda (d)
          (and (eq? (def-kind d) 'value)
            (string-starts? (symbol->string (def-name d)) "hint")
          ) ;and
        ) ;lambda
        (lib-defines info)
      ) ;filter
    ) ;define

    (define (signature-value d)
      (let ((v (caddr (def-expr d))))
        (if (and (pair? v) (pair? (cdr v)) (quote-marker? (car v))) (cadr v) v)
      ) ;let
    ) ;define

    (define (case-entries expr)
      (let loop
        ((clauses (cdr expr)) (acc '()))
        (if (null? clauses)
          (reverse acc)
          (let* ((c (car clauses))
                 (head
                   (if (and (pair? c) (pair? (cdr c))) (car c) #f)
                 ) ;head
                 (var
                   (if (and (pair? c) (pair? (cdr c))) (cadr c) #f)
                 ) ;var
                ) ;
            (if
              (and (pair? head) (symbol? var) (not (eq? (car head) 'else)))
              (loop (cdr clauses)
                (append acc (map (lambda (n) (list n var (form-line c))) head))
              ) ;loop
              (loop (cdr clauses) acc)
            ) ;if
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (query-define info qname)
      (let loop
        ((ds (lib-defines info)))
        (cond ((null? ds) #f)
              ((eq? (def-name (car ds)) qname) (car ds))
              (else (loop (cdr ds)))
        ) ;cond
      ) ;let
    ) ;define

    (define (registered-entries info qname)
      (let ((qd (query-define info qname)))
        (let find-case
          ((body (if qd (cddr (def-expr qd)) #f)))
          (cond ((not body) '())
                ((null? body) '())
                ((and (pair? (car body)) (eq? (caar body) 'case)) (case-entries (car body)))
                (else (find-case (cdr body)))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (find-def name ds)
      (let loop
        ((ds ds))
        (cond ((null? ds) #f)
              ((eq? (def-name (car ds)) name) (car ds))
              (else (loop (cdr ds)))
        ) ;cond
      ) ;let
    ) ;define

    (define (type-ok? t)
      (cond ((symbol? t) #t)
            ((and (pair? t) (eq? (car t) 'or) (proper-list? t))
             (every (lambda (m) (or (symbol? m) (boolean? m))) (cdr t))
            ) ;
            (else #f)
      ) ;cond
    ) ;define

    (define (signature-parts sig)
      (let loop
        ((l sig) (params '()))
        (cond ((null? l) #f)
              ((eq? (car l) '->)
               (let ((ret (cdr l)))
                 (and (= (length ret) 1) (list (reverse params) (car ret)))
               ) ;let
              ) ;
              (else (loop (cdr l) (cons (car l) params)))
        ) ;cond
      ) ;let
    ) ;define

    (define (signature-ok? sig)
      (and (proper-list? sig)
        (let ((parts (signature-parts sig)))
          (and parts (every type-ok? (car parts)) (type-ok? (cadr parts)))
        ) ;let
      ) ;and
    ) ;define

    (define (signature-arity sig)
      (let ((parts (signature-parts sig)))
        (if parts (length (car parts)) #f)
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
