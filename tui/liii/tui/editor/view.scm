;;
;; Copyright (c) 2025 Mario Zechner
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.
;;
(define-library (liii tui editor view)
  (export render-editor-lines render-line-with-cursor editor-visual-cursor
    %editor-layout-width
  ) ;export
  (import (scheme base)
    (scheme write)
    (liii base)
    (liii list)
    (liii string)
    (liii unicode)
    (liii tui text-width)
  ) ;import
  (begin

    (define (%editor-layout-width width)
      (if (<= width 1) width (- width 1))
    ) ;define

    (define (%cursor-split line col)
      (let ((len (utf8-string-length line)))
        (let loop
          ((i 0))
          (cond ((>= i len) (list (utf8-substring line 0 len) #f ""))
                ((> (display-width-prefix line (+ i 1)) col)
                 (list (utf8-substring line 0 i)
                   (utf8-substring line i (+ i 1))
                   (if (>= (+ i 1) len) "" (utf8-substring line (+ i 1) len))
                 ) ;list
                ) ;
                (else (loop (+ i 1)))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (render-line-with-cursor line col focused? cursor-style)
      (if (or (not focused?) (eq? cursor-style 'hardware))
        line
        (let* ((split (%cursor-split line (max 0 col)))
               (before (car split))
               (cursor-char (cadr split))
               (after (caddr split))
               (pad (if cursor-char 0 (- (max 0 col) (display-width before))))
               (padded (if (> pad 0) (string-append before (make-string pad #\space)) before))
              ) ;
          (case cursor-style
           ((bar)
            (string-append padded "|" (if cursor-char (string-append cursor-char after) ""))
           ) ;
           (else (string-append padded
                   "\x1b;[7m"
                   (if cursor-char cursor-char " ")
                   "\x1b;[0m"
                   after
                 ) ;string-append
           ) ;else
          ) ;case
        ) ;let*
      ) ;if
    ) ;define

    (define (%count-tail-spaces str end)
      (let loop
        ((i end) (n 0))
        (if (<= i 0)
          n
          (if (string=? (utf8-substring str (- i 1) i) " ") (loop (- i 1) (+ n 1)) n)
        ) ;if
      ) ;let
    ) ;define

    (define (editor-visual-cursor lines row col width)
      (let loop
        ((rest lines) (r 0) (visual-row 0))
        (if (null? rest)
          (list visual-row 0)
          (let ((parts (wrap-text (car rest) width)))
            (if (= r row)
              (let* ((line (car rest))
                     (safe-col (max 0 (min col (utf8-string-length line))))
                     (prefix-parts (wrap-text (utf8-substring line 0 safe-col) width))
                     (last-part (car (reverse prefix-parts)))
                     (raw-col (if (= (length prefix-parts) 1)
                                (display-width-prefix line safe-col)
                                (+ (display-width last-part) (%count-tail-spaces line safe-col))
                              ) ;if
                     ) ;raw-col
                     (display-col (if (and (> width 0) (> raw-col width)) width raw-col))
                     (prefix-row (+ visual-row (- (length prefix-parts) 1)))
                    ) ;
                (if (and (> width 0) (< safe-col (utf8-string-length line)) (>= raw-col width))
                  (list (+ prefix-row 1) 0)
                  (list prefix-row display-col)
                ) ;if
              ) ;let*
              (loop (cdr rest) (+ r 1) (+ visual-row (length parts)))
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (render-editor-lines lines row col focused? placeholder width cursor-style)
      (let* ((empty? (and (= (length lines) 1) (string=? (car lines) ""))))
        (if (and empty? (not (string=? placeholder "")) (not focused?))
          (wrap-text placeholder width)
          (append-map
            (lambda (line r)
              (let ((parts (wrap-text line width)))
                (if (and focused? (= r row))
                  (let* ((pos (editor-visual-cursor (list line) 0 col width))
                         (cursor-row (car pos))
                         (cursor-col (cadr pos))
                        ) ;
                    (map (lambda (part part-row)
                           (if (= part-row cursor-row)
                             (render-line-with-cursor part cursor-col #t cursor-style)
                             part
                           ) ;if
                         ) ;lambda
                      parts
                      (iota (length parts))
                    ) ;map
                  ) ;let*
                  parts
                ) ;if
              ) ;let
            ) ;lambda
            lines
            (iota (length lines))
          ) ;append-map
        ) ;if
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
