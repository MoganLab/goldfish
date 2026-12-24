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


(define-library (liii goldcheck type-hint compat)
  (import (scheme base) (liii list))
  (export %accepts?)
  (begin

    (define %type-groups
      '((number? integer? real? rational?)
        (string?)
        (boolean?)
        (symbol?)
        (char?)
        (procedure?)
        (vector?)
        (pair? list? null?))
    ) ;define

    (define (%group-of t)
      (let loop
        ((gs %type-groups) (i 0))
        (cond ((null? gs) #f)
              ((memq t (car gs)) i)
              (else (loop (cdr gs) (+ i 1)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%accepts? expected actual)
      (cond ((eq? expected 'any?) #t)
            ((not actual) #t)
            ((eq? actual 'unknown) #t)
            ((pair? actual)
             (and (eq? (car actual) 'or)
               (let loop
                 ((ms (cdr actual)))
                 (cond ((null? ms) #t)
                       ((%accepts-1 expected (if (eq? (car ms) #f) 'boolean? (car ms)))
                        (loop (cdr ms))
                       ) ;
                       (else #f)
                 ) ;cond
               ) ;let
             ) ;and
            ) ;
            ((pair? expected)
             (if (eq? (car expected) 'or)
               (let loop
                 ((ms (cdr expected)))
                 (cond ((null? ms) #f)
                       ((eq? (car ms) #f) (loop (cdr ms)))
                       ((%accepts? (car ms) actual) #t)
                       (else (loop (cdr ms)))
                 ) ;cond
               ) ;let
               #t
             ) ;if
            ) ;
            ((symbol? expected)
             (or (eq? actual expected)
               (and (memq actual '(integer? real? rational?)) (eq? expected 'number?))
               (not
                 (and (%group-of actual)
                   (%group-of expected)
                   (not (= (%group-of actual) (%group-of expected)))
                 ) ;and
               ) ;not
             ) ;or
            ) ;
            (else #t)
      ) ;cond
    ) ;define

    (define (%accepts-1 expected member-type)
      (if (not (symbol? expected))
        #t
        (or (eq? member-type expected)
          (eq? expected 'any?)
          (not
            (and (%group-of member-type)
              (%group-of expected)
              (not (= (%group-of member-type) (%group-of expected)))
            ) ;and
          ) ;not
        ) ;or
      ) ;if
    ) ;define

  ) ;begin
) ;define-library
