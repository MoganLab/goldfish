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

(define-library (liii cmark block blockquote)
  (import (scheme base))
  (import (liii cmark block line))
  (export blockquote-line? collect-blockquote-lines unquote-blockquote-line)
  (begin
    (define (blockquote-marker-index line)
      (let ((len (string-length line)))
        (let loop
          ((i 0))
          (cond ((>= i len) #f)
                ((and (< i 3) (char=? (string-ref line i) #\space)) (loop (+ i 1)))
                ((char=? (string-ref line i) #\>) i)
                (else #f)
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (blockquote-line? line)
      (if (blockquote-marker-index line) #t #f)
    ) ;define

    (define (collect-blockquote-lines lines)
      (let loop
        ((remaining lines) (collected '()))
        (cond ((null? remaining) (cons (reverse collected) '()))
              ((blockquote-line? (car remaining))
               (loop (cdr remaining) (cons (car remaining) collected))
              ) ;
              (else (cons (reverse collected) remaining))
        ) ;cond
      ) ;let
    ) ;define

    (define (unquote-blockquote-line line)
      (let ((quote-index (blockquote-marker-index line)))
        (if quote-index
          (let ((rest (substring line (+ quote-index 1))))
            (if
              (and (> (string-length rest) 0)
                (or (char=? (string-ref rest 0) #\space) (char=? (string-ref rest 0) #\tab))
              ) ;and
              (if (char=? (string-ref rest 0) #\space)
                (expand-leading-tabs (substring rest 1) (+ quote-index 2))
                (expand-leading-tabs rest (+ quote-index 2))
              ) ;if
              (expand-leading-tabs rest (+ quote-index 1))
            ) ;if
          ) ;let
          line
        ) ;if
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
