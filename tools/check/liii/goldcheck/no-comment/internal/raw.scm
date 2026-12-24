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
;; distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
;; WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

;; 原始字符串 #"...\"..." 的跳过辅助：状态 (cons i line) 的 car 为位置，
;; 跳过命名 delimiter 的 raw string，跨行时回调 on-newline。拆分为独立模块
;; 以降低 internal/scan.scm 的语法树嵌套深度。

(define-library (liii goldcheck no-comment internal raw)
  (import (scheme base) (liii string))
  (export %skip-raw-string)
  (begin

    (define (%i st)
      (car st)
    ) ;define
    (define (%set-i! st v)
      (set-car! st v)
    ) ;define
    (define (%advance-line! st)
      (set-cdr! st (+ (cdr st) 1))
    ) ;define

    (define (%skip-raw-string src len st on-newline)
      (%set-i! st (+ (%i st) 2))
      (let ((delim-end
              (let loop
                ((j (%i st)))
                (if (>= j len) len (if (char=? (string-ref src j) #\") j (loop (+ j 1))))
              ) ;let
            ) ;delim-end
           ) ;
        (cond ((>= delim-end len) (%set-i! st len))
              ((string-null? (substring src (%i st) delim-end))
               (skip-empty-delim src len st on-newline delim-end)
              ) ;
              (else (skip-named-delim src len st on-newline delim-end))
        ) ;cond
      ) ;let
    ) ;define

    (define (skip-empty-delim src len st on-newline start)
      (let loop
        ((j (+ start 1)))
        (cond ((>= (+ j 1) len) (%set-i! st len))
              ((and (char=? (string-ref src j) #\") (char=? (string-ref src (+ j 1)) #\"))
               (%set-i! st (+ j 2))
              ) ;
              ((char=? (string-ref src j) #\newline)
               (%advance-line! st)
               (on-newline)
               (loop (+ j 1))
              ) ;
              (else (loop (+ j 1)))
        ) ;cond
      ) ;let
    ) ;define
    (define (skip-named-delim src len st on-newline delim-end)
      (let ((delim (substring src (%i st) delim-end)) (dlen (- delim-end (%i st))))
        (let loop
          ((j (+ delim-end 1)) (matched 0))
          (cond ((>= j len) (%set-i! st len))
                ((and (< matched dlen) (char=? (string-ref src j) (string-ref delim matched)))
                 (let ((nm (+ matched 1)))
                   (if
                     (and (= nm dlen) (< (+ j 1) len) (char=? (string-ref src (+ j 1)) #\"))
                     (%set-i! st (+ j 2))
                     (loop (+ j 1) nm)
                   ) ;if
                 ) ;let
                ) ;
                ((char=? (string-ref src j) #\newline)
                 (%advance-line! st)
                 (on-newline)
                 (loop (+ j 1) 0)
                ) ;
                (else (loop (+ j 1) 0))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
