;;
;; Copyright (C) 2026 Liii Network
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

(define-library (liii cmark block heading-code)
  (import (scheme base))
  (import (scheme char))
  (import (only (liii list) drop-while))
  (import (liii cmark text))
  (import (liii cmark block line))
  (export first-word parse-fence-line fenced-code-start?
    collect-fenced-code-block-lines fenced-code-block-end? indented-code-line?
    strip-code-indent collect-indented-code-block-lines setext-underline?
    setext-heading-level setext-heading-start? parse-atx-heading-line
    atx-heading-line?
  ) ;export
  (begin
    (define (first-word str)
      (if (string=? str "")
        ""
        (let ((sp (string-index str #\space 0)))
          (if sp (substring str 0 sp) str)
        ) ;let
      ) ;if
    ) ;define

    (define (parse-fence-line line)
      (let* ((len (string-length line)) (indent (count-leading-spaces line)))
        (and (<= indent 3)
          (< indent len)
          (let ((c (string-ref line indent)))
            (and (or (char=? c #\`) (char=? c #\~))
              (let* ((fence-len (char-run-length line indent c))
                     (raw-info (string-trim (substring line (+ indent fence-len) len)))
                    ) ;
                (and (>= fence-len 3)
                  (or (char=? c #\~) (not (string-index raw-info #\` 0)))
                  (list c fence-len indent (first-word raw-info))
                ) ;and
              ) ;let*
            ) ;and
          ) ;let
        ) ;and
      ) ;let*
    ) ;define

    (define (fenced-code-start? line)
      (if (parse-fence-line line) #t #f)
    ) ;define

    (define (collect-fenced-code-block-lines lines)
      (let* ((fence (parse-fence-line (car lines)))
             (fence-char (car fence))
             (fence-len (cadr fence))
            ) ;
        (let loop
          ((remaining (cdr lines)) (collected (list (car lines))))
          (cond ((null? remaining) (cons (reverse collected) '()))
                ((fenced-code-block-end? fence-char fence-len (car remaining))
                 (cons (reverse (cons (car remaining) collected)) (cdr remaining))
                ) ;
                (else (loop (cdr remaining) (cons (car remaining) collected)))
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (fenced-code-block-end? fence-char fence-len line)
      (let* ((len (string-length line)) (indent (count-leading-spaces line)))
        (and (<= indent 3)
          (< indent len)
          (char=? (string-ref line indent) fence-char)
          (let ((run-len (char-run-length line indent fence-char)))
            (and (>= run-len fence-len)
              (= (skip-ascii-whitespace line (+ indent run-len)) len)
            ) ;and
          ) ;let
        ) ;and
      ) ;let*
    ) ;define

    (define (indented-code-line? line)
      (and (> (string-length line) 0)
        (or (char=? (string-ref line 0) #\tab)
          (and (>= (string-length line) 4)
            (char=? (string-ref line 0) #\space)
            (char=? (string-ref line 1) #\space)
            (char=? (string-ref line 2) #\space)
            (char=? (string-ref line 3) #\space)
          ) ;and
        ) ;or
      ) ;and
    ) ;define

    (define (unindent-code-line line)
      (if (and (> (string-length line) 0) (char=? (string-ref line 0) #\tab))
        (substring line 1)
        (substring line 4)
      ) ;if
    ) ;define

    (define (strip-code-indent indent line)
      (let ((n (min indent (count-leading-spaces line))))
        (substring line n)
      ) ;let
    ) ;define

    (define (collect-indented-code-block-lines lines)
      (let loop
        ((remaining (trim-leading-blank-or-whitespace-lines lines)) (collected '()))
        (cond ((null? remaining) (cons (reverse collected) '()))
              ((indented-code-line? (car remaining))
               (loop (cdr remaining) (cons (unindent-code-line (car remaining)) collected))
              ) ;
              ((blank-or-whitespace-line? (car remaining))
               (let ((trimmed (trim-leading-blank-or-whitespace-lines (cdr remaining))))
                 (if (and (pair? trimmed) (indented-code-line? (car trimmed)))
                   (loop (cdr remaining) (cons "" collected))
                   (cons (reverse collected) remaining)
                 ) ;if
               ) ;let
              ) ;
              (else (cons (reverse collected) remaining))
        ) ;cond
      ) ;let
    ) ;define

    (define (trim-leading-blank-or-whitespace-lines lines)
      (drop-while blank-or-whitespace-line? lines)
    ) ;define

    (define (setext-underline? line)
      (and (<= (count-leading-spaces line) 3)
        (let ((trimmed (string-trim line)))
          (and (> (string-length trimmed) 0)
            (let ((first-char (string-ref trimmed 0)))
              (and (or (char=? first-char #\=) (char=? first-char #\-))
                (let loop
                  ((i 1))
                  (or (>= i (string-length trimmed))
                    (and (char=? (string-ref trimmed i) first-char) (loop (+ i 1)))
                  ) ;or
                ) ;let
              ) ;and
            ) ;let
          ) ;and
        ) ;let
      ) ;and
    ) ;define

    (define (setext-heading-level line)
      (let ((trimmed (string-trim line)))
        (if (and (> (string-length trimmed) 0) (char=? (string-ref trimmed 0) #\=)) 1 2)
      ) ;let
    ) ;define

    (define (setext-heading-start? lines)
      (and (pair? lines)
        (pair? (cdr lines))
        (not (blank-line? (car lines)))
        (setext-underline? (cadr lines))
      ) ;and
    ) ;define

    (define (heading-marker-terminated? line hash-count marker-start)
      (let ((len (string-length line)))
        (or (= (+ marker-start hash-count) len)
          (char-whitespace? (string-ref line (+ marker-start hash-count)))
        ) ;or
      ) ;let
    ) ;define

    (define (normalize-atx-content line hash-count marker-start)
      (let* ((len (string-length line))
             (start (skip-ascii-whitespace line (+ marker-start hash-count)))
             (content (if (>= start len) "" (substring line start len)))
            ) ;
        (strip-atx-closing-sequence content)
      ) ;let*
    ) ;define

    (define (strip-atx-closing-sequence content)
      (let* ((trimmed (string-trim-right content)) (len (string-length trimmed)))
        (let loop
          ((i (- len 1)))
          (cond ((< i 0) trimmed)
                ((char=? (string-ref trimmed i) #\#) (loop (- i 1)))
                ((ascii-whitespace? (string-ref trimmed i))
                 (let loop2
                   ((j (- i 1)))
                   (if (and (>= j 0) (ascii-whitespace? (string-ref trimmed j)))
                     (loop2 (- j 1))
                     (string-append (substring trimmed 0 (+ j 1))
                       " "
                       (substring trimmed (+ i 1) len)
                     ) ;string-append
                   ) ;if
                 ) ;let
                ) ;
                (else trimmed)
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (parse-atx-heading-line line)
      (let* ((len (string-length line)) (marker-start (skip-ascii-whitespace line 0)))
        (and (<= marker-start 3)
          (let ((hash-count (char-run-length line marker-start #\#)))
            (and (> hash-count 0)
              (<= hash-count 6)
              (heading-marker-terminated? line hash-count marker-start)
              (cons hash-count (normalize-atx-content line hash-count marker-start))
            ) ;and
          ) ;let
        ) ;and
      ) ;let*
    ) ;define

    (define (atx-heading-line? line)
      (if (parse-atx-heading-line line) #t #f)
    ) ;define
  ) ;begin
) ;define-library
