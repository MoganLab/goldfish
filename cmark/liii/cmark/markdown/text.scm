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
(define-library (liii cmark markdown text)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark markdown util))
  (import (only (liii cmark text) string-join string-prefix-at?))
  (export escape-text escape-text-at-line-start escape-table-cell-text
    escape-image-alt-plain-text
  ) ;export
  (begin
    (define %always-escape-chars '(#\\ #\` #\* #\_ #\[ #\] #\< #\> #\$ #\~))

    (define %table-cell-escape-chars (cons #\| %always-escape-chars))

    (define (escape-text str)
      (%escape-with %always-escape-chars str)
    ) ;define

    (define (escape-text-at-line-start str)
      (if (string=? str "")
        ""
        (let ((head (string-ref str 0)))
          (cond
           ((char=? head #\#)
            (string-append "\\#"
              (%escape-with %always-escape-chars (substring str 1 (string-length str)))
            ) ;string-append
           ) ;
           ((or (char=? head #\-) (char=? head #\+) (char=? head #\*))
            (string-append "\\"
              (string head)
              (%escape-with %always-escape-chars (substring str 1 (string-length str)))
            ) ;string-append
           ) ;
           ((char=? head #\>)
            (string-append "\\>"
              (%escape-with %always-escape-chars (substring str 1 (string-length str)))
            ) ;string-append
           ) ;
           ((char=? head #\=)
            (string-append "\\="
              (%escape-with %always-escape-chars (substring str 1 (string-length str)))
            ) ;string-append
           ) ;
           ((and (char-numeric? head) (starts-with-list-marker? str))
            (escape-leading-list-marker str)
           ) ;
           (else (%escape-with %always-escape-chars str))
          ) ;cond
        ) ;let
      ) ;if
    ) ;define

    (define (escape-table-cell-text str)
      (%escape-with %table-cell-escape-chars str)
    ) ;define

    (define (escape-image-alt-plain-text str)
      (%escape-with %always-escape-chars str)
    ) ;define

    (define (%escape-with chars str)
      (let ((len (string-length str)))
        (let loop
          ((i 0) (parts '()))
          (if (>= i len)
            (string-join (reverse parts) "")
            (let ((ch (string-ref str i)))
              (cond
               ((memq ch chars) (loop (+ i 1) (cons (string-append "\\" (string ch)) parts)))
               ((and (char=? ch #\:)
                  (or (colon-starts-url-scheme? str i) (colon-starts-emoji? str i))
                ) ;and
                (loop (+ i 1) (cons (string-append "\\:") parts))
               ) ;
               ((and (char=? ch #\&) (amp-starts-entity? str i))
                (loop (+ i 1) (cons "\\&" parts))
               ) ;
               (else (loop (+ i 1) (cons (string ch) parts)))
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (amp-starts-entity? str i)
      (let ((next (char-at str (+ i 1))))
        (and next (or (char-alphabetic? next) (char=? next #\#)))
      ) ;let
    ) ;define

    (define (char-at str i)
      (if (or (< i 0) (>= i (string-length str))) #f (string-ref str i))
    ) ;define

    (define (colon-starts-url-scheme? str i)
      (string-prefix-at? str (+ i 1) "//")
    ) ;define

    (define (colon-starts-emoji? str i)
      (let ((len (string-length str)))
        (let loop
          ((j (+ i 1)))
          (cond ((>= j len) #f)
                ((colon-after? str j) (> j (+ i 1)))
                ((shortcode-char? (string-ref str j)) (loop (+ j 1)))
                (else #f)
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (colon-after? str j)
      (and (< j (string-length str)) (char=? (string-ref str j) #\:))
    ) ;define

    (define (shortcode-char? ch)
      (or (char-alphabetic? ch)
        (char-numeric? ch)
        (char=? ch #\_)
        (char=? ch #\+)
        (char=? ch #\-)
      ) ;or
    ) ;define

    (define (starts-with-list-marker? str)
      (let ((len (string-length str)))
        (let loop
          ((i 0))
          (cond ((>= i len) #f)
                ((and (< i 9) (char-numeric? (string-ref str i))) (loop (+ i 1)))
                ((and (> i 0)
                   (< i len)
                   (or (char=? (string-ref str i) #\.) (char=? (string-ref str i) #\)))
                   (or (= (+ i 1) len) (char-whitespace? (string-ref str (+ i 1))))
                 ) ;and
                ) ;
                (else #f)
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (escape-leading-list-marker str)
      (let ((len (string-length str)))
        (let loop
          ((i 0))
          (cond ((>= i len) (%escape-with %always-escape-chars str))
                ((char-numeric? (string-ref str i)) (loop (+ i 1)))
                (else
                  (string-append (substring str 0 i)
                    (string-append "\\" (string (string-ref str i)))
                    (%escape-with %always-escape-chars (substring str (+ i 1) len))
                  ) ;string-append
                ) ;else
          ) ;cond
        ) ;let
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
