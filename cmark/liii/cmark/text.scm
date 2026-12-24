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

(define-library (liii cmark text)
  (import (scheme base))
  (import (liii ascii))
  (import (liii string))
  (export string-prefix? string-prefix-at? string-join string-split-lines
    string-index string-trim-left string-trim-right string-trim find-newline
    strip-trailing-carriage-return count-leading-spaces char-run-length
    skip-ascii-whitespace assoc-ref-default count-leading-indent
    ascii-whitespace? string-index-of char-at? string-at? prepend-rev
    stable-sort restore-math-greek-herk
  ) ;export
  (begin
    (define (string-prefix? prefix str)
      (string-starts? str prefix)
    ) ;define

    (define (string-prefix-at? str pos prefix)
      (let ((prefix-len (string-length prefix)) (len (string-length str)))
        (and (<= (+ pos prefix-len) len)
          (string=? (substring str pos (+ pos prefix-len)) prefix)
        ) ;and
      ) ;let
    ) ;define

    (define (string-trim str)
      (string-trim-both str)
    ) ;define

    (define (find-newline str start)
      (string-index str #\newline start)
    ) ;define

    (define (strip-trailing-carriage-return str)
      (let ((len (string-length str)))
        (if
          (and (> len 0) (char=? (string-ref str (- len 1)) #\return))
          (substring str 0 (- len 1))
          str
        ) ;if
      ) ;let
    ) ;define

    (define (string-split-lines str)
      (let ((len (string-length str)))
        (let loop
          ((start 0) (lines '()))
          (if (> start len)
            (reverse lines)
            (let ((newline-pos (find-newline str start)))
              (if newline-pos
                (loop (+ newline-pos 1)
                  (cons (strip-trailing-carriage-return (substring str start newline-pos)) lines)
                ) ;loop
                (if (= start len)
                  (reverse lines)
                  (reverse (cons (strip-trailing-carriage-return (substring str start len)) lines)
                  ) ;reverse
                ) ;if
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (count-leading-spaces str)
      (let ((len (string-length str)))
        (let loop
          ((i 0))
          (cond ((>= i len) i)
                ((char=? (string-ref str i) #\space) (loop (+ i 1)))
                (else i)
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (char-run-length str start ch)
      (let ((len (string-length str)))
        (let loop
          ((i start))
          (if (and (< i len) (char=? (string-ref str i) ch)) (loop (+ i 1)) (- i start))
        ) ;let
      ) ;let
    ) ;define

    (define (skip-ascii-whitespace str start)
      (let ((len (string-length str)))
        (let loop
          ((i start))
          (if (and (< i len) (ascii-whitespace? (string-ref str i))) (loop (+ i 1)) i)
        ) ;let
      ) ;let
    ) ;define

    (define (assoc-ref-default alist key default)
      (let ((cell (assoc key alist)))
        (if cell (cdr cell) default)
      ) ;let
    ) ;define

    (define (count-leading-indent line)
      (let loop
        ((i 0) (n (string-length line)))
        (if (>= i n)
          i
          (let ((ch (string-ref line i)))
            (if (or (char=? ch #\space) (char=? ch #\tab)) (loop (+ i 1) n) i)
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (string-index-of s sub start)
      (if (string-null? sub)
        (and (>= start 0) (<= start (string-length s)) start)
        (string-position sub s start)
      ) ;if
    ) ;define

    (define (char-at? s pos len ch)
      (and (< pos len) (char=? (string-ref s pos) ch))
    ) ;define

    (define (string-at? s pos sub)
      (and (>= pos 0)
        (<= (+ pos (string-length sub)) (string-length s))
        (string=? sub (substring s pos (+ pos (string-length sub))))
      ) ;and
    ) ;define

    (define (prepend-rev l acc)
      (let add
        ((s l) (a acc))
        (if (null? s) a (add (cdr s) (cons (car s) a)))
      ) ;let
    ) ;define

    (define (stable-sort xs lt)
      (define (merge a b)
        (let loop
          ((a a) (b b) (acc '()))
          (cond ((null? a) (prepend-rev b acc))
                ((null? b) (prepend-rev a acc))
                ((lt (car b) (car a)) (loop a (cdr b) (cons (car b) acc)))
                (else (loop (cdr a) b (cons (car a) acc)))
          ) ;cond
        ) ;let
      ) ;define
      (define (split-half x n)
        (let loop
          ((x x) (k n) (first '()))
          (if (or (= k 0) (null? x))
            (cons (reverse first) x)
            (loop (cdr x) (- k 1) (cons (car x) first))
          ) ;if
        ) ;let
      ) ;define
      (let rec
        ((x xs))
        (if (or (null? x) (null? (cdr x)))
          x
          (let* ((n (quotient (length x) 2))
                 (parts (split-half x n))
                 (left (rec (car parts)))
                 (right (rec (cdr parts)))
                ) ;
            (reverse (merge left right))
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (restore-math-greek-herk s)
      (let* ((s1 (string-replace s "<#3C6>" "<varphi>"))
             (s2 (string-replace s1 "<#03C6>" "<varphi>"))
             (s3 (string-replace s2 "<#3D5>" "<phi>"))
             (s4 (string-replace s3 "<#03D5>" "<phi>"))
             (s5 (string-replace s4 "<#3D6>" "<varpi>"))
            ) ;
        (string-replace s5 "<#03D6>" "<varpi>")
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
