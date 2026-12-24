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
(define-library (liii cmark markdown code)
  (import (scheme base))
  (import (liii cmark markdown util))
  (export code-span-delimiter code-span-content code-fence-length)
  (begin
    (define (code-span-delimiter literal)
      (let ((run (longest-char-run #\` literal)))
        (make-string-repeat #\` (max 1 (+ run 1)))
      ) ;let
    ) ;define

    (define (code-span-content literal)
      (let ((len (string-length literal)))
        (cond ((= len 0) "")
              ((or (char=? (string-ref literal 0) #\space)
                 (char=? (string-ref literal (- len 1)) #\space)
                 (char=? (string-ref literal 0) #\`)
                 (char=? (string-ref literal (- len 1)) #\`)
               ) ;or
               (string-append " " literal " ")
              ) ;
              (else literal)
        ) ;cond
      ) ;let
    ) ;define

    (define (code-fence-length literal)
      (let ((run (longest-char-run #\` literal)))
        (max 3 (+ run 1))
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
