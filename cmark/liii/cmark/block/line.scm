;;;
;;; 行级判定工具（markdown 块级解析共用）
;;;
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
(define-library (liii cmark block line)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark text))
  (export blank-line? blank-or-whitespace-line? thematic-break-line?
    expand-leading-tabs
  ) ;export
  (begin
    (define (blank-line? line)
      (string=? line "")
    ) ;define

    (define (expand-leading-tabs line . maybe-start-col)
      (let ((start-col (if (null? maybe-start-col) 0 (car maybe-start-col))))
        (let ((len (string-length line)))
          (let loop
            ((pos 0) (column start-col) (parts '()))
            (cond ((>= pos len) (string-join (reverse parts) ""))
                  ((char=? (string-ref line pos) #\space)
                   (loop (+ pos 1) (+ column 1) (cons " " parts))
                  ) ;
                  ((char=? (string-ref line pos) #\tab)
                   (let ((spaces (- 4 (modulo column 4))))
                     (loop (+ pos 1) (+ column spaces) (cons (make-string spaces #\space) parts))
                   ) ;let
                  ) ;
                  (else (string-append (string-join (reverse parts) "") (substring line pos len)))
            ) ;cond
          ) ;let
        ) ;let
      ) ;let
    ) ;define

    (define (blank-or-whitespace-line? line)
      (string=? (string-trim line) "")
    ) ;define

    (define (thematic-break-line? line)
      (let ((indent (count-leading-spaces line)))
        (and (<= indent 3)
          (< indent (string-length line))
          (let ((trimmed (substring line indent)))
            (and (>= (string-length trimmed) 3)
              (let ((c (string-ref trimmed 0)))
                (and (or (char=? c #\-) (char=? c #\*) (char=? c #\_))
                  (let loop
                    ((i 1) (count 1))
                    (cond ((>= i (string-length trimmed)) (>= count 3))
                          ((char=? (string-ref trimmed i) c) (loop (+ i 1) (+ count 1)))
                          ((ascii-whitespace? (string-ref trimmed i)) (loop (+ i 1) count))
                          (else #f)
                    ) ;cond
                  ) ;let
                ) ;and
              ) ;let
            ) ;and
          ) ;let
        ) ;and
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
