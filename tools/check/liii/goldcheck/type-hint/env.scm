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


(define-library (liii goldcheck type-hint env)
  (import (scheme base)
    (scheme file)
    (liii base)
    (liii list)
    (liii string)
    (liii gfproject config)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint util)
    (liii goldcheck type-hint hint-data)
  ) ;import
  (export build-env build-import-env all-hint-roots full-coverage? hint-roots-of
    hint-root-of library-file source-closure defining-libs exporting-libs
    hint-lib-file cached-library-info import-library-name
  ) ;export
  (begin

    (define (hint-root-of hint-file)
      (let loop
        ((pre '()) (rest (split-slash (normalize-sep hint-file))))
        (cond ((null? rest) #f)
              ((string=? (car rest) "hint")
               (join-strings (append (reverse pre) '("hint")) "/")
              ) ;
              (else (loop (cons (car rest) pre) (cdr rest)))
        ) ;cond
      ) ;let
    ) ;define

    (define (global-hint-roots)
      (gfproject-hint-dirs)
    ) ;define

    (define (board-hint-roots prefix)
      (map
        (lambda (g) (join-strings (append prefix (split-slash g)) "/"))
        (global-hint-roots)
      ) ;map
    ) ;define

    (define (global-hint-roots-of hint-file)
      (let loop
        ((pre '()) (rest (split-slash (normalize-sep hint-file))))
        (cond ((null? rest) '())
              ((and (string=? (car rest) "tools")
                 (pair? (cdr rest))
                 (pair? (cddr rest))
                 (string=? (caddr rest) "hint")
               ) ;and
               (board-hint-roots (reverse pre))
              ) ;
              ((string=? (car rest) "hint") (board-hint-roots (reverse (cdr (reverse pre)))))
              (else (loop (cons (car rest) pre) (cdr rest)))
        ) ;cond
      ) ;let
    ) ;define

    (define (dedup-strings xs)
      (let loop
        ((rest xs) (acc '()))
        (if (null? rest)
          (reverse acc)
          (if (member (car rest) acc string=?)
            (loop (cdr rest) acc)
            (loop (cdr rest) (cons (car rest) acc))
          ) ;if
        ) ;if
      ) ;let
    ) ;define

    (define (hint-roots-of hint-file)
      (let ((local (hint-root-of hint-file)))
        (if (not local)
          '()
          (dedup-strings (cons local (global-hint-roots-of hint-file)))
        ) ;if
      ) ;let
    ) ;define

    (define %lib-info-cache '())

    (define (cached-library-info path)
      (if (not (and path (file-exists? path)))
        #f
        (let ((hit (assq path %lib-info-cache)))
          (if hit
            (cdr hit)
            (let ((info (parse-library-file path)))
              (set! %lib-info-cache (cons (cons path info) %lib-info-cache))
              info
            ) ;let
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (source-closure oinfo roots)
      (let loop
        ((queue (lib-imports oinfo))
         (depth 1)
         (acc (list (cons 0 oinfo)))
         (seen (list (lib-name oinfo)))
        ) ;
        (if (null? queue)
          (reverse acc)
          (let ((lib (car queue)))
            (if (member lib seen equal?)
              (loop (cdr queue) depth acc seen)
              (let ((info (cached-library-info (library-file roots lib #t))))
                (if (not info)
                  (loop (cdr queue) depth acc (cons lib seen))
                  (loop (append (cdr queue) (lib-imports info))
                    (+ depth 1)
                    (cons (cons depth info) acc)
                    (cons lib seen)
                  ) ;loop
                ) ;if
              ) ;let
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (defining-libs name closure)
      (filter
        (lambda (c) (assq name (lib-defines (cdr c))))
        closure
      ) ;filter
    ) ;define

    (define (exporting-libs name closure)
      (filter
        (lambda (c) (memq name (lib-exports (cdr c))))
        closure
      ) ;filter
    ) ;define

    (define (hint-lib-file lib-name roots)
      (library-file roots lib-name #f)
    ) ;define

    (define (entry->binding e vars)
      (let ((d (find-def (cadr e) vars)))
        (cons (car e) (if d (signature-value d) #f))
      ) ;let
    ) ;define

    (define (hint-env-entries info)
      (let* ((qname (query-func-name (lib-name info)))
             (vars (hint-var-defs info))
             (entries (registered-entries info qname))
            ) ;
        (filter
          (lambda (kv) (and (cdr kv) (list? (cdr kv))))
          (map (lambda (e) (entry->binding e vars)) entries)
        ) ;filter
      ) ;let*
    ) ;define

    (define (import-library-name clause)
      (if (and (pair? clause)
            (memq (car clause) '(except only prefix rename for library))
          ) ;and
        (import-library-name (cadr clause))
        clause
      ) ;if
    ) ;define

    (define (source-roots-of hint-root)
      (let* ((comps (split-slash (normalize-sep hint-root)))
             (source
               (if
                 (and (pair? comps) (string=? (car (reverse comps)) "hint"))
                 (reverse (cdr (reverse comps)))
                 #f
               ) ;if
             ) ;source
            ) ;
        (cond ((not source) (list hint-root))
              ((null? source) (list "."))
              ((and (= (length source) 1) (member (car source) '("r7rs"
                                                                 "goldfish")))
               '("r7rs" "goldfish" "library")
              ) ;
              (else (list (join-strings source "/")))
        ) ;cond
      ) ;let*
    ) ;define

    (define (library-file-in-root root lib-syms)
      (let ((path (string-append root "/" (join-strings (map symbol->string lib-syms) "/") ".scm")
            ) ;path
           ) ;
        (if (file-exists? path) path #f)
      ) ;let
    ) ;define

    (define (library-file roots lib-syms source?)
      (if (null? roots)
        #f
        (let ((cands (if source? (source-roots-of (car roots)) (list (car roots)))))
          (let loop
            ((cs cands))
            (if (null? cs)
              (library-file (cdr roots) lib-syms source?)
              (let ((hit (library-file-in-root (car cs) lib-syms)))
                (if hit hit (loop (cdr cs)))
              ) ;let
            ) ;if
          ) ;let
        ) ;let
      ) ;if
    ) ;define

    (define (parse-library-at path)
      (and path (cached-library-info path))
    ) ;define

    (define (public-bindings bindings oinfo)
      (if oinfo
        (filter (lambda (binding) (memq (car binding) (lib-exports oinfo))) bindings)
        bindings
      ) ;if
    ) ;define

    (define (dependency-env imports roots visited)
      (let loop
        ((libs imports) (env '()) (seen visited))
        (if (null? libs)
          (list env seen)
          (let ((result (load-library-env (import-library-name (car libs)) roots seen)))
            (loop (cdr libs) (append env (car result)) (cadr result))
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define %lib-env-cache '())

    (define (load-library-env lib-syms roots visited)
      (if (member lib-syms visited equal?)
        (list '() visited)
        (let ((hit (assoc lib-syms %lib-env-cache equal?)))
          (if hit
            (list (cdr hit) (cons lib-syms visited))
            (let* ((seen (cons lib-syms visited))
                   (hint-info (parse-library-at (library-file roots lib-syms #f)))
                   (oinfo (parse-library-at (library-file roots lib-syms #t)))
                   (own (if hint-info (hint-env-entries hint-info) '()))
                   (deps (dependency-env (if oinfo (lib-imports oinfo) '()) roots seen))
                   (env (public-bindings (append own (car deps)) oinfo))
                  ) ;
              (set! %lib-env-cache (cons (cons lib-syms env) %lib-env-cache))
              (list env (cadr deps))
            ) ;let*
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (build-env oinfo hint-file)
      (let* ((roots (hint-roots-of hint-file))
             (own-info (parse-library-file hint-file))
             (own (if own-info (hint-env-entries own-info) '()))
             (deps (car (dependency-env (lib-imports oinfo) roots '())))
             (builtins (car (load-library-env '(scheme base) roots '())))
            ) ;
        (append own deps builtins)
      ) ;let*
    ) ;define

    (define (full-coverage? env oinfo)
      (every (lambda (name) (assq name env)) (lib-exports oinfo))
    ) ;define

    (define (repo-root-prefix)
      (let ((root (or (gfproject-root) (find-repo-root))))
        (if (and root (string? root) (not (string=? root "")))
          (if (string-ends? root "/") root (string-append root "/"))
          ""
        ) ;if
      ) ;let
    ) ;define

    (define (all-hint-roots)
      (let ((prefix (repo-root-prefix)))
        (map (lambda (d) (string-append prefix d)) (global-hint-roots))
      ) ;let
    ) ;define

    (define (build-import-env imports)
      (let* ((roots (all-hint-roots))
             (deps (car (dependency-env imports roots '())))
             (builtins (car (load-library-env '(scheme base) roots '())))
            ) ;
        (append deps builtins)
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
