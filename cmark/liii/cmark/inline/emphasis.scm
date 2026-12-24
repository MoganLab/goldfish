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

(define-library (liii cmark inline emphasis)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark inline char))
  (export left-flanking? right-flanking? marker-run-len intraword-run?
    emph-start? strong-start? backslash-escaped-at? find-marker-run-start
  ) ;export
  (begin
    (define (left-flanking? str pos run-len)
      (let ((len (string-length str)))
        (and (< (+ pos run-len) len)
          (not (unicode-whitespace-at? str (+ pos run-len)))
          (or (not (unicode-punctuation-at? str (+ pos run-len)))
            (or (= pos 0)
              (unicode-whitespace-before? str pos)
              (unicode-punctuation-before? str pos)
            ) ;or
          ) ;or
        ) ;and
      ) ;let
    ) ;define

    (define (right-flanking? str pos run-len)
      (let ((len (string-length str)))
        (and (> pos 0)
          (not (unicode-whitespace-before? str pos))
          (or (not (unicode-punctuation-before? str pos))
            (or (>= (+ pos run-len) len)
              (let ((next-start (+ pos run-len)))
                (or (unicode-whitespace-at? str next-start)
                  (unicode-punctuation-at? str next-start)
                ) ;or
              ) ;let
            ) ;or
          ) ;or
        ) ;and
      ) ;let
    ) ;define

    (define (marker-run-len str pos)
      (let ((len (string-length str)) (marker (string-ref str pos)))
        (let loop
          ((p pos) (n 0))
          (if (and (< p len)
                (char=? (string-ref str p) marker)
                (not (backslash-escaped-at? str p))
              ) ;and
            (loop (+ p 1) (+ n 1))
            n
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (intraword-run? str pos run-len)
      (and (> pos 0)
        (< (+ pos run-len) (string-length str))
        (let ((prev-start (previous-char-start str pos)) (next-start (+ pos run-len)))
          (and (>= prev-start 0)
            (not (unicode-whitespace-at? str prev-start))
            (not (unicode-punctuation-at? str prev-start))
            (not (unicode-whitespace-at? str next-start))
            (not (unicode-punctuation-at? str next-start))
          ) ;and
        ) ;let
      ) ;and
    ) ;define

    (define (emph-start? str pos)
      (and (< pos (string-length str))
        (or (char=? (string-ref str pos) #\*) (char=? (string-ref str pos) #\_))
        (or (= pos 0) (not (char=? (string-ref str (- pos 1)) (string-ref str pos))))
        (let ((run-len (marker-run-len str pos)))
          (and (odd? run-len)
            (left-flanking? str pos run-len)
            (or (char=? (string-ref str pos) #\*) (not (intraword-run? str pos run-len)))
          ) ;and
        ) ;let
      ) ;and
    ) ;define

    (define (strong-start? str pos)
      (and (< (+ pos 1) (string-length str))
        (or (char=? (string-ref str pos) #\*) (char=? (string-ref str pos) #\_))
        (or (= pos 0) (not (char=? (string-ref str (- pos 1)) (string-ref str pos))))
        (let ((run-len (marker-run-len str pos)))
          (and (even? run-len)
            (>= run-len 2)
            (left-flanking? str pos run-len)
            (or (char=? (string-ref str pos) #\*) (not (intraword-run? str pos run-len)))
          ) ;and
        ) ;let
      ) ;and
    ) ;define

    (define (backslash-escaped-at? str pos)
      (and (> pos 0)
        (char=? (string-ref str (- pos 1)) #\\)
        (or (< (- pos 1) 1) (not (char=? (string-ref str (- pos 2)) #\\)))
      ) ;and
    ) ;define

    (define (find-marker-run-start str pos)
      (let ((marker (string-ref str pos)))
        (let loop
          ((p pos))
          (if
            (and (> p 0)
              (char=? (string-ref str (- p 1)) marker)
              (not (backslash-escaped-at? str (- p 1)))
            ) ;and
            (loop (- p 1))
            p
          ) ;if
        ) ;let
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
