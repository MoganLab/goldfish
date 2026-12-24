;;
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

(define-library (liii tui mouse)
  (export make-mouse-event mouse-event? mouse-event-type mouse-event-button
    mouse-event-x mouse-event-y mouse-event-shift? mouse-event-ctrl?
    mouse-event-alt? mouse-event-time mouse-event-click? parse-mouse-event
    mouse-sequence?
  ) ;export
  (import (scheme base) (liii base) (liii error) (liii string))
  (begin

    (define-record-type <mouse-event>
      (%make-mouse-event type button x y shift? ctrl? alt? time)
      mouse-event?
      (type mouse-event-type)
      (button mouse-event-button)
      (x mouse-event-x)
      (y mouse-event-y)
      (shift? mouse-event-shift?)
      (ctrl? mouse-event-ctrl?)
      (alt? mouse-event-alt?)
      (time mouse-event-time)
    ) ;define-record-type

    (define (make-mouse-event type button x y . opt)
      (let ((shift? (and (pair? opt) (car opt)))
            (ctrl? (and (pair? opt) (pair? (cdr opt)) (cadr opt)))
            (alt? (and (pair? opt) (pair? (cdr opt)) (pair? (cddr opt)) (caddr opt)))
            (time (and (pair? opt)
                    (pair? (cdr opt))
                    (pair? (cddr opt))
                    (pair? (cdddr opt))
                    (cadddr opt)
                  ) ;and
            ) ;time
           ) ;
        (%make-mouse-event type
          button
          x
          y
          (and shift? #t)
          (and ctrl? #t)
          (and alt? #t)
          time
        ) ;%make-mouse-event
      ) ;let
    ) ;define

    (define (%decode-button b)
      (case (modulo b 4)
            ((0) 'left)
            ((1) 'middle)
            ((2) 'right)
            (else 'none)
      ) ;case
    ) ;define

    (define (%split-mouse-params str)
      (let ((parts (string-split str ";")))
        (if (= (length parts) 3)
          (let ((b (string->number (car parts)))
                (x (string->number (cadr parts)))
                (y (string->number (caddr parts)))
               ) ;
            (if (and b x y) (list b x y) #f)
          ) ;let
          #f
        ) ;if
      ) ;let
    ) ;define

    (define (%event-type b release?)
      (cond
       ((>= b 64) (if (= (modulo b 4) 0) 'wheel-up 'wheel-down))
       (release? 'release)
       ((>= (modulo b 128) 32) 'drag)
       (else 'press)
      ) ;cond
    ) ;define

    (define (%event-button b release?)
      (cond ((>= b 64) 'none)
            ((and release? (= (modulo b 4) 3)) 'none)
            (else (%decode-button b))
      ) ;cond
    ) ;define

    (define (parse-mouse-event str . opt-time)
      (unless (string? str)
        (type-error "parse-mouse-event: str must be a string")
      ) ;unless
      (let ((len (string-length str)) (now-ms (and (pair? opt-time) (car opt-time))))
        (if
          (and (>= len 9)
            (char=? (string-ref str 0) #\x1b)
            (char=? (string-ref str 1) #\[)
            (char=? (string-ref str 2) #\<)
            (or (char=? (string-ref str (- len 1)) #\M)
              (char=? (string-ref str (- len 1)) #\m)
            ) ;or
          ) ;and
          (let ((params (%split-mouse-params (substring str 3 (- len 1)))))
            (if params
              (let* ((b (car params))
                     (x (cadr params))
                     (y (caddr params))
                     (release? (char=? (string-ref str (- len 1)) #\m))
                    ) ;
                (%make-mouse-event (%event-type b release?)
                  (%event-button b release?)
                  (- x 1)
                  (- y 1)
                  (= (modulo (quotient b 4) 2) 1)
                  (>= (modulo b 32) 16)
                  (>= (modulo b 16) 8)
                  now-ms
                ) ;%make-mouse-event
              ) ;let*
              #f
            ) ;if
          ) ;let
          #f
        ) ;if
      ) ;let
    ) ;define

    (define (mouse-sequence? str)
      (and (parse-mouse-event str) #t)
    ) ;define

    (define (mouse-event-click? ev)
      (unless (mouse-event? ev)
        (type-error "mouse-event-click?: ev must be a mouse-event")
      ) ;unless
      (eq? (mouse-event-type ev) 'click)
    ) ;define

  ) ;begin
) ;define-library
