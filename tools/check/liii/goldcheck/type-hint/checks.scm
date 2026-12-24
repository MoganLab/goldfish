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


(define-library (liii goldcheck type-hint checks)
  (import (scheme base)
    (scheme file)
    (liii base)
    (liii list)
    (liii string)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint util)
    (liii goldcheck type-hint hint-data)
  ) ;import
  (export check-a1 check-a2 check-a3 check-var check-a5 check-b)
  (begin

    (define (check-a1 rel hint-file info)
      (let ((expected (expected-lib-name hint-file)) (actual (lib-name info)))
        (if (and expected (not (equal? expected actual)))
          (list (list 'type-hint
                  rel
                  (lib-line info)
                  (string-append "library name ("
                    (syms-join actual)
                    ") does not match file path (expected ("
                    (syms-join expected)
                    "))"
                  ) ;string-append
                ) ;list
          ) ;list
          '()
        ) ;if
      ) ;let
    ) ;define

    (define (check-a2 rel info qname)
      (if (memq qname (lib-exports info))
        '()
        (list (list 'type-hint
                rel
                (lib-line info)
                (string-append "standard query function "
                  (symbol->string qname)
                  " must be exported"
                ) ;string-append
              ) ;list
        ) ;list
      ) ;if
    ) ;define

    (define (check-a3 rel info)
      (let loop
        ((imps (lib-imports info)) (acc '()))
        (if (null? imps)
          (reverse acc)
          (let ((imp (car imps)))
            (loop (cdr imps)
              (if (and (pair? imp) (eq? (car imp) 'hint))
                (cons (list 'type-hint
                        rel
                        (lib-line info)
                        (string-append "hint libraries must not import other hint libraries: ("
                          (syms-join imp)
                          ")"
                        ) ;string-append
                      ) ;list
                  acc
                ) ;cons
                acc
              ) ;if
            ) ;loop
          ) ;let
        ) ;if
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

    (define (check-var rel d)
      (let ((sigs (signature-value d))
            (line (def-line d))
            (name (symbol->string (def-name d)))
           ) ;
        (if (not (proper-list? sigs))
          (list (list 'type-hint
                  rel
                  line
                  (string-append name ": signature data is not a proper list")
                ) ;list
          ) ;list
          (append
            (let loop
              ((ss sigs) (acc '()))
              (if (null? ss)
                (reverse acc)
                (loop (cdr ss)
                  (if (signature-ok? (car ss))
                    acc
                    (cons
                      (list 'type-hint
                        rel
                        line
                        (string-append name ": invalid signature " (object->string (car ss)))
                      ) ;list
                      acc
                    ) ;cons
                  ) ;if
                ) ;loop
              ) ;if
            ) ;let
            (let has-dup
              ((ss sigs))
              (cond ((null? ss) '())
                    ((member (car ss) (cdr ss))
                     (list (list 'type-hint rel line (string-append name ": duplicate signatures")))
                    ) ;
                    (else (has-dup (cdr ss)))
              ) ;cond
            ) ;let
          ) ;append
        ) ;if
      ) ;let
    ) ;define

    (define (check-a5 rel vars entries query-exists?)
      (let ((var-names (map def-name vars)) (entry-vars (dedup (map cadr entries))))
        (append
          (let loop
            ((evs entry-vars) (acc '()))
            (if (null? evs)
              (reverse acc)
              (loop (cdr evs)
                (if (memq (car evs) var-names)
                  acc
                  (cons
                    (list 'type-hint
                      rel
                      1
                      (string-append (symbol->string (car evs))
                        " registered in query but not defined"
                      ) ;string-append
                    ) ;list
                    acc
                  ) ;cons
                ) ;if
              ) ;loop
            ) ;if
          ) ;let
          (if (not query-exists?)
            '()
            (let loop
              ((vns var-names) (acc '()))
              (if (null? vns)
                (reverse acc)
                (loop (cdr vns)
                  (if (memq (car vns) entry-vars)
                    acc
                    (cons
                      (list 'type-hint
                        rel
                        (def-line (find-def (car vns) vars))
                        (string-append (symbol->string (car vns))
                          " defined but not registered in query"
                        ) ;string-append
                      ) ;list
                      acc
                    ) ;cons
                  ) ;if
                ) ;loop
              ) ;if
            ) ;let
          ) ;if
        ) ;append
      ) ;let
    ) ;define

    (define (sig-arities var vars)
      (let ((d (find-def var vars)))
        (if (not d)
          #f
          (let ((sigs (signature-value d)))
            (if (proper-list? sigs)
              (let loop
                ((ss sigs) (acc '()))
                (if (null? ss)
                  (reverse acc)
                  (let ((n (signature-arity (car ss))))
                    (loop (cdr ss) (if n (cons n acc) acc))
                  ) ;let
                ) ;if
              ) ;let
              '()
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (arity-set numbers)
      (sort-numbers (dedup numbers))
    ) ;define

    (define (check-b-entry rel e odefs vars)
      (let* ((name (car e)) (od (find-def name odefs)) (line (list-ref e 2)))
        (cond ((not od) '())
              ((eq? (def-kind od) 'lambda)
               (check-arity-mismatch rel
                 line
                 name
                 (sig-arities (cadr e) vars)
                 (list (def-arity od))
                 "definition arity"
               ) ;check-arity-mismatch
              ) ;
              ((eq? (def-kind od) 'case-lambda)
               (check-arity-mismatch rel
                 line
                 name
                 (sig-arities (cadr e) vars)
                 (def-arity od)
                 "case-lambda clauses"
               ) ;check-arity-mismatch
              ) ;
              ((eq? (def-kind od) 'star)
               (check-arity-mismatch rel
                 line
                 name
                 (sig-arities (cadr e) vars)
                 (def-arity od)
                 "define* parameters"
               ) ;check-arity-mismatch
              ) ;
              (else '())
        ) ;cond
      ) ;let*
    ) ;define

    (define (check-arity-mismatch rel line name sc actual detail)
      (if
        (and sc (not (equal? (arity-set sc) (arity-set actual))))
        (list
          (list 'type-hint
            rel
            line
            (string-append (symbol->string name)
              ": signature arities "
              (join-strings (map number->string sc) " ")
              " do not match "
              detail
              " "
              (join-strings (map number->string actual) " ")
            ) ;string-append
          ) ;list
        ) ;list
        '()
      ) ;if
    ) ;define

    (define (check-b rel hint-file entries vars)
      (let ((orig (orig-lib-path hint-file)))
        (if (not (and orig (file-exists? orig)))
          '()
          (let ((oinfo (parse-library-file orig)))
            (if (not oinfo)
              '()
              (let ((odefs (lib-defines oinfo)))
                (let loop
                  ((es entries) (acc '()))
                  (if (null? es)
                    (reverse acc)
                    (loop (cdr es) (append acc (check-b-entry rel (car es) odefs vars)))
                  ) ;if
                ) ;let
              ) ;let
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
