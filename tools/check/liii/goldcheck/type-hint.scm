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


(define-library (liii goldcheck type-hint)
  (import (scheme base)
    (scheme file)
    (scheme write)
    (liii base)
    (liii list)
    (liii string)
    (liii path)
    (liii gfproject config)
    (liii goldcheck path)
    (liii goldcheck type-hint parse)
    (liii goldcheck type-hint util)
    (liii goldcheck type-hint hint-data)
    (liii goldcheck type-hint checks)
    (liii goldcheck type-hint infer)
    (liii goldcheck type-hint env)
    (liii goldcheck type-hint owner)
    (liii goldcheck type-hint target)
  ) ;import
  (export scan-hint-libs check-type-hint check-type-hint-all
    check-type-hint-file check-type-hint-duplicates check-type-hint-except
    type-hint-status-lines reachable-hint-files display-type-hint-statuses
    display-type-hint-status
  ) ;export
  (begin

    (define (hint-dirs)
      (let ((root (gfproject-root)))
        (let ((prefix
                (if (and root (string? root) (not (string=? root "")))
                  (if (string-ends? root "/") root (string-append root "/"))
                  ""
                ) ;if
              ) ;prefix
             ) ;
          (map (lambda (d) (string-append prefix d)) (gfproject-hint-dirs))
        ) ;let
      ) ;let
    ) ;define

    (define (scan-scm-dir dir)
      (if (not (path-dir? (path dir)))
        '()
        (let ((entries (path-list-path (path dir))))
          (let loop
            ((i 0) (acc '()))
            (if (>= i (vector-length entries))
              acc
              (let* ((entry (vector-ref entries i))
                     (s (path->string entry))
                     (bname (path-name (path s)))
                    ) ;
                (cond
                 ((and (path-file? entry) (string-ends? bname ".scm"))
                  (loop (+ i 1) (cons (relativize-path s) acc))
                 ) ;
                 ((and (path-dir? entry)
                    (not (string=? bname ".git"))
                    (not (string=? bname ".cache"))
                    (not (string=? bname ".pi"))
                  ) ;and
                  (loop (+ i 1) (append acc (scan-scm-dir s)))
                 ) ;
                 (else (loop (+ i 1) acc))
                ) ;cond
              ) ;let*
            ) ;if
          ) ;let
        ) ;let
      ) ;if
    ) ;define

    (define (scan-hint-libs)
      (let loop
        ((dirs (hint-dirs)) (acc '()))
        (if (null? dirs) acc (loop (cdr dirs) (append (scan-scm-dir (car dirs)) acc)))
      ) ;let
    ) ;define

    (define (check-type-hint hint-file)
      (let ((rel (relativize-path hint-file)))
        (let ((info (parse-library-file hint-file)))
          (if (not info)
            '()
            (let* ((qname (query-func-name (lib-name info)))
                   (vars (hint-var-defs info))
                   (query-exists? (and (query-define info qname) #t))
                   (entries (registered-entries info qname))
                   (orig (orig-lib-path hint-file))
                   (oinfo (and orig (file-exists? orig) (parse-library-file orig)))
                   (roots (hint-roots-of hint-file))
                  ) ;
              (append (check-a1 rel hint-file info)
                (check-a2 rel info qname)
                (check-a3 rel info)
                (apply append (map (lambda (d) (check-var rel d)) vars))
                (check-a5 rel vars entries query-exists?)
                (check-b rel hint-file entries vars)
                (check-a7 rel info oinfo roots)
                (check-infer hint-file)
              ) ;append
            ) ;let*
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (dep-hints file)
      (check-dep-hints check-type-hint file)
    ) ;define

    (define (own-hint-file file)
      (let* ((info (cached-library-info file))
             (h (and info (hint-lib-file (lib-name info) (all-hint-roots))))
            ) ;
        (and h (string? h) (file-exists? h) h)
      ) ;let*
    ) ;define

    (define (check-type-hint-file file)
      (let ((local (hint-root-of file)))
        (if local
          (append (check-type-hint file) (dep-hints file))
          (let ((hint (own-hint-file file)))
            (if hint
              (append (check-type-hint hint) (dep-hints hint) (check-infer hint))
              (append (dep-hints file) (check-file-infer file))
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (type-hint-status-line hint-file violations)
      (let ((info (parse-library-file hint-file)))
        (if (not info)
          #f
          (let* ((orig (orig-lib-path hint-file))
                 (oinfo (and orig (file-exists? orig) (parse-library-file orig)))
                 (env (and oinfo (build-env oinfo hint-file)))
                 (full? (and env (full-coverage? env oinfo) #t))
                 (rel (relativize-path hint-file))
                 (orig-rel (and orig (relativize-path orig)))
                 (failed?
                   (any
                     (lambda (v)
                       (or (string=? (cadr v) rel) (and orig-rel (string=? (cadr v) orig-rel)))
                     ) ;lambda
                     violations
                   ) ;any
                 ) ;failed?
                 (name (lib-name info))
                 (name-text
                   (syms-join (if (eq? (car name) 'hint) (cdr name) name))
                 ) ;name-text
                ) ;
            (string-append "  ["
              (if full? "FULL" "PARTIAL")
              " "
              (if failed? "FAIL" "PASS")
              "\t] ("
              name-text
              ")"
            ) ;string-append
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (type-hint-status-lines hint-files violations)
      (let loop
        ((files hint-files) (acc '()))
        (if (null? files)
          (reverse acc)
          (let ((line (type-hint-status-line (car files) violations)))
            (loop (cdr files) (if line (cons line acc) acc))
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (display-type-hint-statuses hint-files violations)
      (for-each (lambda (line) (display line) (newline))
        (type-hint-status-lines hint-files violations)
      ) ;for-each
    ) ;define

    (define (display-type-hint-status result files)
      (let ((hs (reachable-hint-files files)))
        (display-type-hint-statuses (if (null? hs) (scan-hint-libs) hs)
          (vector->list (cadddr result))
        ) ;display-type-hint-statuses
      ) ;let
    ) ;define

    (define (check-type-hint-all)
      (let ((files (scan-hint-libs)))
        (append (apply append (map check-type-hint files))
          (check-type-hint-duplicates files)
        ) ;append
      ) ;let
    ) ;define

    (define (check-type-hint-except checked-files)
      (let* ((checked (map relativize-path checked-files))
             (files (scan-hint-libs))
             (todo
               (filter
                 (lambda (f) (not (member (relativize-path f) checked string=?)))
                 files
               ) ;filter
             ) ;todo
            ) ;
        (append (apply append (map check-type-hint todo))
          (check-type-hint-duplicates files)
        ) ;append
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
