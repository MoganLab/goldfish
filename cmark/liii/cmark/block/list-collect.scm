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

(define-library (liii cmark block list-collect)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark text))
  (import (liii cmark block line))
  (import (liii cmark block list))
  (export collect-bullet-list-items collect-ordered-list-items
    list-indented-continuation-line? normalize-list-item-line
    normalize-bullet-list-item-line strip-list-continuation-indent
    list-tightness
  ) ;export
  (begin
    (define (collect-bullet-list-items lines)
      (collect-list-items lines markdown-unordered-list-item? collect-list-item-lines)
    ) ;define

    (define (collect-ordered-list-items lines)
      (collect-list-items lines markdown-ordered-list-item? collect-list-item-lines)
    ) ;define

    (define (collect-list-items lines item-start? collect-item-lines)
      (let loop
        ((remaining lines) (items '()) (content-indents '()) (first-marker #f))
        (if
          (and (pair? remaining)
            (not (thematic-break-line? (car remaining)))
            (item-start? (car remaining))
            (or (not first-marker) (same-list-marker? (car remaining) first-marker))
          ) ;and
          (let* ((parsed (collect-item-lines remaining))
                 (item-lines (car parsed))
                 (item-content-indent (cadr parsed))
                 (rest-lines (cddr parsed))
                 (first-marker (or first-marker (parse-markdown-list-marker (car remaining))))
                ) ;
            (loop rest-lines
              (cons item-lines items)
              (cons item-content-indent content-indents)
              first-marker
            ) ;loop
          ) ;let*
          (cons (cons (reverse items) (reverse content-indents)) remaining)
        ) ;if
      ) ;let
    ) ;define

    (define (same-list-marker? line marker)
      (let ((m (parse-markdown-list-marker line)))
        (and m
          (eq? (markdown-list-marker-type m) (markdown-list-marker-type marker))
          (eq? (markdown-list-marker-delimiter m) (markdown-list-marker-delimiter marker))
        ) ;and
      ) ;let
    ) ;define

    (define (collect-list-item-lines lines)
      (let* ((first-line (car lines))
             (first-marker (parse-markdown-list-marker first-line))
             (content-indent (markdown-list-marker-content-indent first-marker))
             (empty-item? (string=? (markdown-list-marker-body first-marker) ""))
            ) ;
        (let loop
          ((remaining (cdr lines))
           (collected (if empty-item? '() (list (markdown-list-marker-body first-marker))))
           (after-blank? #f)
          ) ;
          (cond
           ((null? remaining)
            (cons (trim-trailing-blank-lines (reverse collected)) (cons content-indent '()))
           ) ;
           ((same-list-item? (car remaining) first-marker)
            (cons (reverse collected) (cons content-indent remaining))
           ) ;
           ((and (list-item-marker-line? (car remaining))
              (< (count-leading-spaces (car remaining)) content-indent)
            ) ;and
            (finish-list-item collected content-indent remaining)
           ) ;
           ((and (thematic-break-line? (car remaining))
              (< (count-leading-spaces (car remaining)) content-indent)
            ) ;and
            (finish-list-item collected content-indent remaining)
           ) ;
           ((blank-or-whitespace-line? (car remaining))
            (loop (cdr remaining) (cons "" collected) #t)
           ) ;
           ((and after-blank?
              (if empty-item?
                (not (list-item-marker-line? (car remaining)))
                (< (count-leading-spaces (car remaining)) content-indent)
              ) ;if
            ) ;and
            (finish-list-item collected content-indent remaining)
           ) ;
           (else
             (loop (cdr remaining)
               (cons (normalize-list-item-line (car remaining) content-indent) collected)
               #f
             ) ;loop
           ) ;else
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (trim-trailing-blank-lines lines)
      (reverse (trim-leading-blank-lines (reverse lines)))
    ) ;define

    (define (finish-list-item collected content-indent remaining)
      (cons (trim-trailing-blank-lines (reverse collected))
        (cons content-indent remaining)
      ) ;cons
    ) ;define

    (define (trim-leading-blank-lines lines)
      (cond ((null? lines) '())
            ((blank-or-whitespace-line? (car lines)) (trim-leading-blank-lines (cdr lines)))
            (else lines)
      ) ;cond
    ) ;define

    (define (list-indented-continuation-line? line . maybe-indent)
      (let ((required-indent (if (null? maybe-indent) 2 (car maybe-indent))))
        (or (and (> (string-length line) 0) (char=? (string-ref line 0) #\tab))
          (let ((spaces (count-leading-spaces line)))
            (or (>= spaces required-indent) (>= spaces 2))
          ) ;let
        ) ;or
      ) ;let
    ) ;define

    (define (normalize-list-item-line line . maybe-indent)
      (let ((required-indent (if (null? maybe-indent) 2 (car maybe-indent))))
        (if (list-indented-continuation-line? line required-indent)
          (strip-list-continuation-indent line required-indent)
          line
        ) ;if
      ) ;let
    ) ;define

    (define (normalize-bullet-list-item-line line)
      (normalize-list-item-line line 2)
    ) ;define

    (define (strip-list-continuation-indent line . maybe-indent)
      (let ((required-indent (if (null? maybe-indent) 2 (car maybe-indent))))
        (cond
         ((and (> (string-length line) 0) (char=? (string-ref line 0) #\tab))
          (substring line 1)
         ) ;
         ((>= (count-leading-spaces line) required-indent)
          (substring line required-indent)
         ) ;
         (else line)
        ) ;cond
      ) ;let
    ) ;define

    (define (fence-line? line)
      (let* ((len (string-length line)) (indent (count-leading-spaces line)))
        (and (<= indent 3)
          (< indent len)
          (let ((c (string-ref line indent)))
            (and (or (char=? c #\`) (char=? c #\~))
              (let loop
                ((i (+ indent 1)))
                (if (and (< i len) (char=? (string-ref line i) c))
                  (loop (+ i 1))
                  (and (>= (- i indent) 3) (string=? (string-trim (substring line i len)) ""))
                ) ;if
              ) ;let
            ) ;and
          ) ;let
        ) ;and
      ) ;let*
    ) ;define

    (define (list-tightness item-lines-list content-indents)
      (if (any-item-has-blank-line? item-lines-list content-indents) 'loose 'tight)
    ) ;define

    (define (any-item-has-blank-line? item-lines-list content-indents)
      (cond ((null? item-lines-list) #f)
            ((list-item-has-blank-line? (car item-lines-list) (car content-indents)) #t)
            (else (any-item-has-blank-line? (cdr item-lines-list) (cdr content-indents)))
      ) ;cond
    ) ;define

    (define (list-item-has-blank-line? lines content-indent)
      (let loop
        ((remaining lines) (in-fence? #f) (prev-line #f))
        (cond ((null? remaining) #f)
              ((fence-line? (car remaining))
               (loop (cdr remaining) (not in-fence?) (car remaining))
              ) ;
              ((blank-or-whitespace-line? (car remaining))
               (if in-fence?
                 (loop (cdr remaining) #t prev-line)
                 (blank-line-loosens? (cdr remaining) content-indent prev-line)
               ) ;if
              ) ;
              (else (loop (cdr remaining) in-fence? (car remaining)))
        ) ;cond
      ) ;let
    ) ;define

    (define (fence-length line)
      (let* ((indent (count-leading-spaces line))
             (len (string-length line))
             (c (string-ref line indent))
            ) ;
        (let loop
          ((i (+ indent 1)))
          (if (and (< i len) (char=? (string-ref line i) c)) (loop (+ i 1)) (- i indent))
        ) ;let
      ) ;let*
    ) ;define

    (define (fence-has-closing? line rest)
      (let* ((indent (count-leading-spaces line))
             (c (string-ref line indent))
             (n (fence-length line))
            ) ;
        (let loop
          ((remaining rest))
          (cond ((null? remaining) #f)
                ((and (fence-line? (car remaining))
                   (let ((i2 (count-leading-spaces (car remaining))))
                     (and (char=? (string-ref (car remaining) i2) c)
                       (>= (fence-length (car remaining)) n)
                     ) ;and
                   ) ;let
                 ) ;and
                 #t
                ) ;
                (else (loop (cdr remaining)))
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (blank-line-loosens? lines content-indent prev-line)
      (cond ((null? lines) #t)
            ((blank-or-whitespace-line? (car lines))
             (blank-line-loosens? (cdr lines) content-indent prev-line)
            ) ;
            ((fence-line? (car lines))
             (if (fence-has-closing? (car lines) (cdr lines)) #t #f)
            ) ;
            (else
              (let ((indent (count-leading-spaces (car lines))))
                (if (and prev-line (list-item-marker-line? prev-line))
                  (< indent 2)
                  (or (< indent 2) (>= indent 4))
                ) ;if
              ) ;let
            ) ;else
      ) ;cond
    ) ;define
  ) ;begin
) ;define-library
