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
(define-library (liii cmark markdown document)
  (import (scheme base))
  (import (liii cmark markdown util))
  (import (liii cmark markdown validate))
  (import (liii cmark markdown blocks))
  (export render-md-stem-document)
  (begin
    (define (render-md-stem-document body)
      (if (null? body) "" (join-lines (interpose-empty-line (map render-block body))))
    ) ;define

    (define (interpose-empty-line line-lists)
      (let loop
        ((rem line-lists) (acc '()) (first? #t))
        (cond ((null? rem) (reverse acc))
              ((null? (car rem)) (loop (cdr rem) acc first?))
              (first?
                (loop (cdr rem) (append (reverse (car rem)) acc) #f)
              ) ;first?
              (else
                (loop (cdr rem) (append (reverse (car rem)) (cons "" acc)) #f)
              ) ;else
        ) ;cond
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
