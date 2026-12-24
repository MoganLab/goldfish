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

(define-library (liii cmark inline math)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark node))
  (import (liii cmark text))
  (export math-block-start?)
  (export math-block-end?)
  (export parse-math-block)
  (export math-inline-start?)
  (export parse-math-inline)
  (begin

    (define (single-line-bracket-math? line)
      (let ((len (string-length line)))
        (and (> len 3)
          (string-prefix? "\\[" line)
          (char=? (string-ref line (- len 2)) #\\)
          (char=? (string-ref line (- len 1)) #\])
        ) ;and
      ) ;let
    ) ;define

    (define (single-line-dollar-math? line)
      (let ((len (string-length line)))
        (and (> len 4)
          (string-prefix? "$$" line)
          (char=? (string-ref line (- len 2)) #\$)
          (char=? (string-ref line (- len 1)) #\$)
        ) ;and
      ) ;let
    ) ;define

    (define (math-block-start? line)
      (or (string=? line "$$")
        (string=? line "\\[")
        (single-line-bracket-math? line)
        (single-line-dollar-math? line)
      ) ;or
    ) ;define

    (define (math-block-end? line)
      (or (string=? line "$$") (string=? line "\\]"))
    ) ;define

    (define (parse-math-block lines)
      (define (fenced-math-fence line)
        (cond
         ((and (>= (string-length line) 3)
            (string-prefix? "```" line)
            (string=? (string-trim (substring line 3)) "math")
          ) ;and
          "```"
         ) ;
         ((and (>= (string-length line) 3)
            (string-prefix? "~~~" line)
            (string=? (string-trim (substring line 3)) "math")
          ) ;and
          "~~~"
         ) ;
         (else #f)
        ) ;cond
      ) ;define
      (define (fenced-math-end-line? fence line)
        (and (string-prefix? fence line)
          (string=? (string-trim (substring line (string-length fence))) "")
        ) ;and
      ) ;define
      (if (null? lines)
        (make-cmark-math-block "")
        (let* ((first-line (string-trim (car lines))) (fence (fenced-math-fence first-line)))
          (if (single-line-bracket-math? first-line)
            (make-cmark-math-block
              (string-trim (substring first-line 2 (- (string-length first-line) 2)))
            ) ;make-cmark-math-block
            (if (single-line-dollar-math? first-line)
              (make-cmark-math-block
                (string-trim (substring first-line 2 (- (string-length first-line) 2)))
              ) ;make-cmark-math-block
              (let ((close-delim (if (string=? first-line "\\[") "\\]" "$$")))
                (let loop
                  ((rest (cdr lines)) (content-lines '()))
                  (cond
                   ((null? rest)
                    (make-cmark-math-block (string-join (reverse content-lines) "\n"))
                   ) ;
                   ((and fence (fenced-math-end-line? fence (string-trim (car rest))))
                    (make-cmark-math-block (string-join (reverse content-lines) "\n"))
                   ) ;
                   ((and (not fence) (string=? (string-trim (car rest)) close-delim))
                    (make-cmark-math-block (string-join (reverse content-lines) "\n"))
                   ) ;
                   (else (loop (cdr rest) (cons (car rest) content-lines)))
                  ) ;cond
                ) ;let
              ) ;let
            ) ;if
          ) ;if
        ) ;let*
      ) ;if
    ) ;define

    (define (math-inline-start? str pos)
      (and (< pos (string-length str))
        (let ((ch (string-ref str pos)))
          (or (char=? ch #\$)
            (and (char=? ch #\\)
              (< (+ pos 1) (string-length str))
              (char=? (string-ref str (+ pos 1)) #\()
            ) ;and
          ) ;or
        ) ;let
      ) ;and
    ) ;define

    (define (unescaped-close-paren-index str start)
      (let ((len (string-length str)))
        (let loop
          ((i start))
          (cond ((>= (+ i 1) len) #f)
                ((and (char=? (string-ref str i) #\\)
                   (char=? (string-ref str (+ i 1)) #\))
                   (not (char=? (string-ref str (- i 1)) #\\))
                 ) ;and
                 i
                ) ;
                (else (loop (+ i 1)))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (double-dollar-index str start)
      (let ((len (string-length str)))
        (let loop
          ((i start))
          (cond ((>= i len) #f)
                ((and (< (+ i 1) len)
                   (char=? (string-ref str i) #\$)
                   (char=? (string-ref str (+ i 1)) #\$)
                 ) ;and
                 i
                ) ;
                (else (loop (+ i 1)))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (math-inline-candidate? str open close)
      (and (> close (+ open 1))
        (or (>= (+ close 1) (string-length str))
          (not (char-numeric? (string-ref str (+ close 1))))
          (and
            (not (char-numeric? (string-ref str (+ open 1))))
            (or (= open 0) (not (char-numeric? (string-ref str (- open 1)))))
          ) ;and
        ) ;or
      ) ;and
    ) ;define

    (define (math-inline-scan-open? str end-pos)
      (let ((len (string-length str)))
        (let loop
          ((i (+ end-pos 1)))
          (if (>= i len)
            #f
            (let ((ch (string-ref str i)))
              (cond ((char=? ch #\$) (math-inline-candidate? str end-pos i))
                    (else (loop (+ i 1)))
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (parse-single-dollar-math-inline str start)
      (let ((end-pos (string-index str #\$ (+ start 1))))
        (cond ((not end-pos) (cons (make-cmark-text "$") (+ start 1)))
              ((and (> end-pos (+ start 1))
                 (char-whitespace? (string-ref str (- end-pos 1)))
                 (math-inline-scan-open? str end-pos)
               ) ;and
               (cons (make-cmark-text "$") (+ start 1))
              ) ;
              ((math-inline-candidate? str start end-pos)
               (cons (make-cmark-math-inline (substring str (+ start 1) end-pos))
                 (+ end-pos 1)
               ) ;cons
              ) ;
              (else (cons (make-cmark-text "$") (+ start 1)))
        ) ;cond
      ) ;let
    ) ;define

    (define (parse-dollar-math-inline str start len)
      (if
        (and (< (+ start 1) len) (char=? (string-ref str (+ start 1)) #\$))
        (let ((end-pos (double-dollar-index str (+ start 2))))
          (if (and end-pos (> end-pos (+ start 2)))
            (cons (make-cmark-math-inline (substring str (+ start 2) end-pos))
              (+ end-pos 2)
            ) ;cons
            (cons (make-cmark-text "$") (+ start 1))
          ) ;if
        ) ;let
        (parse-single-dollar-math-inline str start)
      ) ;if
    ) ;define

    (define (parse-math-inline str start)
      (let ((len (string-length str)))
        (if (or (>= start len) (= len 0))
          (cons (make-cmark-text "") len)
          (let ((marker (string-ref str start)))
            (cond ((char=? marker #\$) (parse-dollar-math-inline str start len))
                  ((char=? marker #\\)
                   (let ((end-pos (unescaped-close-paren-index str (+ start 2))))
                     (if (and end-pos (> end-pos (+ start 2)))
                       (cons (make-cmark-math-inline (substring str (+ start 2) end-pos))
                         (+ end-pos 2)
                       ) ;cons
                       (cons (make-cmark-text "(") (+ start 2))
                     ) ;if
                   ) ;let
                  ) ;
                  (else (cons (make-cmark-text (substring str start len)) len))
            ) ;cond
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
