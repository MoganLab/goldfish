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
(define-library (liii cmark markdown util)
  (import (scheme base))
  (import (liii error))
  (import (liii cmark text))
  (import (rename (liii cmark text) (string-split-lines %cmark-string-split-lines))
  ) ;import
  (export md-stem-error join-lines string-split-lines append-line-lists
    prefix-lines indent-lines longest-char-run make-string-repeat
  ) ;export
  (begin
    (define (string-split-lines literal)
      (if (string=? literal "")
        '()
        (reverse
          (let loop
            ((rest literal) (acc '()))
            (let ((idx (string-index rest #\newline 0)))
              (if idx
                (loop (substring rest (+ idx 1) (string-length rest))
                  (cons (substring rest 0 idx) acc)
                ) ;loop
                (cons rest acc)
              ) ;if
            ) ;let
          ) ;let
        ) ;reverse
      ) ;if
    ) ;define

    (define (md-stem-error node-type . message)
      (apply error (cons 'md-stem-error (cons node-type message)))
    ) ;define

    (define (join-lines lines)
      (string-join lines "\n")
    ) ;define

    (define (append-line-lists line-lists)
      (apply append line-lists)
    ) ;define

    (define (prefix-lines prefix lines)
      (let ((bare-prefix (string-trim-right prefix)))
        (map (lambda (line) (if (string=? line "") bare-prefix (string-append prefix line)))
          lines
        ) ;map
      ) ;let
    ) ;define

    (define (indent-lines n lines)
      (let ((pad (make-string n #\space)))
        (map (lambda (line) (if (string=? line "") "" (string-append pad line))) lines)
      ) ;let
    ) ;define

    (define (longest-char-run ch str)
      (let ((len (string-length str)))
        (let loop
          ((i 0) (current 0) (best 0))
          (if (>= i len)
            best
            (let ((is-target (char=? (string-ref str i) ch)))
              (if is-target
                (loop (+ i 1) (+ current 1) (max best (+ current 1)))
                (loop (+ i 1) 0 best)
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (make-string-repeat ch count)
      (unless (and (integer? count) (>= count 0))
        (type-error "make-string-repeat: count should be a non-negative integer" count)
      ) ;unless
      (make-string count ch)
    ) ;define
  ) ;begin
) ;define-library
