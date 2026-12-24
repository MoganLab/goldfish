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

(define-library (liii tui scroll-view)
  (export make-scroll-view scroll-view? scroll-view-content
    scroll-view-set-content! scroll-view-offset scroll-view-set-offset!
    scroll-view-follow? scroll-view-set-follow! scroll-view-render-lines
    scroll-view-scroll-by! scroll-view-page-up! scroll-view-page-down!
    scroll-view-to-top! scroll-view-to-bottom! scroll-view-total-lines
    scroll-view-max-offset scroll-view-height scroll-view-invalidate!
  ) ;export
  (import (scheme base)
    (liii base)
    (liii error)
    (liii list)
    (liii string)
    (liii tui component)
  ) ;import
  (begin

    (define-record-type <scroll-view>
      (%make-scroll-view content offset follow? width height total rendered split)
      scroll-view?
      (content %scroll-view-content %scroll-view-content-set!)
      (offset %scroll-view-offset %scroll-view-offset-set!)
      (follow? %scroll-view-follow? %scroll-view-follow?-set!)
      (width %scroll-view-width %scroll-view-width-set!)
      (height %scroll-view-height %scroll-view-height-set!)
      (total %scroll-view-total %scroll-view-total-set!)
      (rendered %scroll-view-rendered %scroll-view-rendered-set!)
      (split %scroll-view-split %scroll-view-split-set!)
    ) ;define-record-type

    (define (%check-scroll-view sv caller)
      (unless (scroll-view? sv)
        (type-error (string-append caller ": expected a <scroll-view>, got " (object->string sv))
        ) ;type-error
      ) ;unless
    ) ;define

    (define (make-scroll-view content)
      (unless (component? content)
        (type-error (string-append "make-scroll-view: expected component, got "
                      (object->string content)
                    ) ;string-append
        ) ;type-error
      ) ;unless
      (%make-scroll-view content 0 #t 80 24 #f #f #f)
    ) ;define

    (define (scroll-view-content sv)
      (%check-scroll-view sv "scroll-view-content")
      (%scroll-view-content sv)
    ) ;define

    (define (scroll-view-set-content! sv content)
      (%check-scroll-view sv "scroll-view-set-content!")
      (unless (component? content)
        (type-error (string-append "scroll-view-set-content!: expected component, got "
                      (object->string content)
                    ) ;string-append
        ) ;type-error
      ) ;unless
      (%scroll-view-content-set! sv content)
      (%scroll-view-total-set! sv #f)
      #t
    ) ;define

    (define (%split-embedded-newlines raw)
      (append-map (lambda (item)
                    (if (string-contains? item "\n") (string-split item "\n") (list item))
                  ) ;lambda
        raw
      ) ;append-map
    ) ;define

    (define (%same-rendered-lines? a b)
      (let loop
        ((x a) (y b))
        (cond ((null? x) (null? y))
              ((null? y) #f)
              ((eq? (car x) (car y)) (loop (cdr x) (cdr y)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (%scroll-content-lines sv width)
      (let* ((raw (component-render (scroll-view-content sv) width))
             (cached-raw (%scroll-view-rendered sv))
             (cached-split (%scroll-view-split sv))
            ) ;
        (cond ((and cached-raw (eq? cached-raw raw)) cached-split)
              ((and cached-raw (%same-rendered-lines? raw cached-raw)) cached-split)
              (else
                (let ((split (%split-embedded-newlines raw)))
                  (%scroll-view-rendered-set! sv raw)
                  (%scroll-view-split-set! sv split)
                  (%scroll-view-total-set! sv #f)
                  split
                ) ;let
              ) ;else
        ) ;cond
      ) ;let*
    ) ;define

    (define (scroll-view-invalidate! sv)
      (%check-scroll-view sv "scroll-view-invalidate!")
      (%scroll-view-total-set! sv #f)
      (%scroll-view-rendered-set! sv #f)
      (%scroll-view-split-set! sv #f)
      #t
    ) ;define

    (define (scroll-view-offset sv)
      (%check-scroll-view sv "scroll-view-offset")
      (%scroll-view-offset sv)
    ) ;define

    (define (scroll-view-set-offset! sv offset)
      (%check-scroll-view sv "scroll-view-set-offset!")
      (unless (and (integer? offset) (exact? offset))
        (type-error (string-append "scroll-view-set-offset!: expected integer, got "
                      (object->string offset)
                    ) ;string-append
        ) ;type-error
      ) ;unless
      (%scroll-view-offset-set! sv (max 0 offset))
      #t
    ) ;define

    (define (scroll-view-follow? sv)
      (%check-scroll-view sv "scroll-view-follow?")
      (%scroll-view-follow? sv)
    ) ;define

    (define (scroll-view-set-follow! sv flag)
      (%check-scroll-view sv "scroll-view-set-follow!")
      (%scroll-view-follow?-set! sv (if flag #t #f))
      #t
    ) ;define

    (define (scroll-view-total-lines sv)
      (%check-scroll-view sv "scroll-view-total-lines")
      (let ((cached (%scroll-view-total sv)))
        (if cached
          cached
          (let* ((lines (%scroll-content-lines sv (%scroll-view-width sv))) (n (length lines)))
            (%scroll-view-total-set! sv n)
            n
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    (define (scroll-view-height sv)
      (%check-scroll-view sv "scroll-view-height")
      (%scroll-view-height sv)
    ) ;define

    (define (scroll-view-max-offset sv)
      (%check-scroll-view sv "scroll-view-max-offset")
      (max 0 (- (scroll-view-total-lines sv) (%scroll-view-height sv)))
    ) ;define

    (define (scroll-view-render-lines sv width height)
      (%check-scroll-view sv "scroll-view-render-lines")
      (unless (and (real? width) (real? height))
        (type-error "scroll-view-render-lines: width and height must be numbers")
      ) ;unless
      (let* ((w (inexact->exact (round width)))
             (h (max 0 (inexact->exact (round height))))
             (lines (%scroll-content-lines sv w))
             (total (length lines))
             (max-offset (max 0 (- total h)))
             (offset
               (if (scroll-view-follow? sv)
                 max-offset
                 (max 0 (min (scroll-view-offset sv) max-offset))
               ) ;if
             ) ;offset
            ) ;
        (%scroll-view-width-set! sv w)
        (%scroll-view-height-set! sv h)
        (%scroll-view-total-set! sv total)
        (scroll-view-set-offset! sv offset)
        (let loop
          ((rest lines) (i 0) (acc '()))
          (cond
           ((or (>= (length acc) h) (null? rest)) (reverse acc))
           ((>= i offset) (loop (cdr rest) (+ i 1) (cons (car rest) acc)))
           (else (loop (cdr rest) (+ i 1) acc))
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (scroll-view-scroll-by! sv delta)
      (%check-scroll-view sv "scroll-view-scroll-by!")
      (unless (and (integer? delta) (exact? delta))
        (type-error (string-append "scroll-view-scroll-by!: expected integer, got "
                      (object->string delta)
                    ) ;string-append
        ) ;type-error
      ) ;unless
      (let* ((max-offset (scroll-view-max-offset sv))
             (offset
               (max 0 (min (+ (scroll-view-offset sv) delta) max-offset))
             ) ;offset
            ) ;
        (scroll-view-set-offset! sv offset)
        (scroll-view-set-follow! sv (>= offset max-offset))
        offset
      ) ;let*
    ) ;define

    (define (scroll-view-page-up! sv)
      (%check-scroll-view sv "scroll-view-page-up!")
      (scroll-view-scroll-by! sv (- (%scroll-view-height sv)))
    ) ;define

    (define (scroll-view-page-down! sv)
      (%check-scroll-view sv "scroll-view-page-down!")
      (scroll-view-scroll-by! sv (%scroll-view-height sv))
    ) ;define

    (define (scroll-view-to-top! sv)
      (%check-scroll-view sv "scroll-view-to-top!")
      (scroll-view-set-offset! sv 0)
      (scroll-view-set-follow! sv #f)
      0
    ) ;define

    (define (scroll-view-to-bottom! sv)
      (%check-scroll-view sv "scroll-view-to-bottom!")
      (let ((max-offset (scroll-view-max-offset sv)))
        (scroll-view-set-offset! sv max-offset)
        (scroll-view-set-follow! sv #t)
        max-offset
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
