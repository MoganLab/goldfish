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

(define-library (liii tui alt-screen)
  (export make-alt-screen alt-screen? alt-screen-terminal alt-screen-lines
    alt-screen-render! alt-screen-normalize alt-screen-clear!
    alt-screen-invalidate! alt-screen-refresh! alt-screen-resize-check!
  ) ;export
  (import (scheme base)
    (scheme write)
    (liii base)
    (liii error)
    (liii list)
    (liii string)
    (liii tui text-width)
    (liii tui terminal)
    (liii tui main-screen buffer)
    (liii tui main-screen diff)
  ) ;import
  (begin

    (define-record-type <alt-screen>
      (%make-alt-screen terminal buffer last-size)
      alt-screen?
      (terminal %alt-screen-terminal)
      (buffer %alt-screen-buffer)
      (last-size %alt-screen-last-size %alt-screen-last-size-set!)
    ) ;define-record-type

    (define (%check-alt-screen screen caller)
      (unless (alt-screen? screen)
        (type-error (string-append caller
                      ": expected an <alt-screen>, got "
                      (object->string screen)
                    ) ;string-append
        ) ;type-error
      ) ;unless
    ) ;define

    (define (make-alt-screen term)
      (unless (terminal? term)
        (type-error (string-append "make-alt-screen: expected terminal, got " (object->string term))
        ) ;type-error
      ) ;unless
      (%make-alt-screen term (make-screen-buffer) #f)
    ) ;define

    (define (alt-screen-terminal screen)
      (%check-alt-screen screen "alt-screen-terminal")
      (%alt-screen-terminal screen)
    ) ;define

    (define (alt-screen-lines screen)
      (%check-alt-screen screen "alt-screen-lines")
      (screen-buffer-lines (%alt-screen-buffer screen))
    ) ;define

    (define (%alt-frame term lines)
      (let* ((size (terminal-size term))
             (w (car size))
             (h (cadr size))
             (normalized (screen-normalize-lines lines "alt-screen-render!"))
            ) ;
        (let loop
          ((rest normalized) (acc '()) (i 0))
          (cond
           ((or (>= i h) (null? rest))
            (append (reverse acc) (make-list (- h (length acc)) ""))
           ) ;
           (else
             (loop (cdr rest) (cons (truncate-to-width (car rest) w "") acc) (+ i 1))
           ) ;else
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

    (define (%render-op! term op w)
      (let ((type (diff-op-type op)) (idx (diff-op-index op)))
        (cond ((eq? type 'keep) #t)
              ((or (eq? type 'update) (eq? type 'append))
               (terminal-set-cursor! term 0 idx)
               (terminal-clear-line-to-end term)
               (terminal-write term (diff-op-text op))
              ) ;
              ((eq? type 'clear) (terminal-set-cursor! term 0 idx) (terminal-clear-line term))
              (else #t)
        ) ;cond
      ) ;let
    ) ;define

    (define (alt-screen-normalize screen lines)
      (%check-alt-screen screen "alt-screen-normalize")
      (%alt-frame (%alt-screen-terminal screen) lines)
    ) ;define

    (define (%single-line-changes old-lines new-lines)
      (let loop
        ((a old-lines) (b new-lines) (y 0) (changed '()))
        (cond
         ((and (null? a) (null? b)) (if (<= (length changed) 1) (reverse changed) #f))
         ((or (null? a) (null? b)) #f)
         ((eq? (car a) (car b)) (loop (cdr a) (cdr b) (+ y 1) changed))
         ((string=? (car a) (car b)) (loop (cdr a) (cdr b) (+ y 1) changed))
         (else (loop (cdr a) (cdr b) (+ y 1) (cons y changed)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%cursor-same? term cur)
      (and cur
        (= (car cur) (car (terminal-cursor term)))
        (= (cdr cur) (cadr (terminal-cursor term)))
      ) ;and
    ) ;define

    (define (%cursor-output? term cur has-changes?)
      (or has-changes?
        (and cur
          (or
            (not (= (car cur) (car (terminal-cursor term))))
            (not (= (cdr cur) (cadr (terminal-cursor term))))
          ) ;or
        ) ;and
        (and (not cur) (terminal-cursor-visible? term))
      ) ;or
    ) ;define

    (define (%render-changed-line! screen buf term cur changes old-lines lines)
      (let* ((w (car (terminal-size term)))
             (y (car changes))
             (new-line (truncate-to-width (list-ref lines y) w ""))
             (new-frame (append (take old-lines y) (list new-line) (drop old-lines (+ y 1))))
            ) ;
        (terminal-begin-sync! term)
        (terminal-set-cursor! term 0 y)
        (terminal-clear-line-to-end term)
        (terminal-write term new-line)
        (screen-buffer-commit! buf new-frame)
        (when cur
          (terminal-set-cursor! term (car cur) (cdr cur))
        ) ;when
        (when (terminal-cursor-visible? term)
          (terminal-hide-cursor! term)
        ) ;when
        (terminal-end-sync! term)
        (terminal-flush term)
        #t
      ) ;let*
    ) ;define

    (define (%render-full-frame! screen buf term cur lines)
      (let* ((frame (%alt-frame term lines))
             (old-lines (screen-buffer-lines buf))
             (dirty? (screen-buffer-dirty? buf))
             (diff-ops (if dirty? (screen-dirty-diff old-lines frame) (screen-diff old-lines frame))
             ) ;diff-ops
             (w (car (terminal-size term)))
             (has-changes? (screen-diff-has-changes? diff-ops))
             (cursor-output? (%cursor-output? term cur has-changes?))
            ) ;
        (when (or has-changes? cursor-output?)
          (terminal-begin-sync! term)
        ) ;when
        (when has-changes?
          (for-each (lambda (op) (%render-op! term op w)) diff-ops)
        ) ;when
        (screen-buffer-commit! buf frame)
        (when cursor-output?
          (when cur
            (terminal-set-cursor! term (car cur) (cdr cur))
          ) ;when
          (when (terminal-cursor-visible? term)
            (terminal-hide-cursor! term)
          ) ;when
        ) ;when
        (when (or has-changes? cursor-output?)
          (terminal-end-sync! term)
        ) ;when
        (terminal-flush term)
        #t
      ) ;let*
    ) ;define

    (define (alt-screen-render! screen lines . opt-cursor)
      (%check-alt-screen screen "alt-screen-render!")
      (let* ((term (%alt-screen-terminal screen))
             (buf (%alt-screen-buffer screen))
             (cur (and (pair? opt-cursor) (car opt-cursor)))
             (cursor-same? (%cursor-same? term cur))
             (old-lines (screen-buffer-lines buf))
             (changes (and (not (screen-buffer-dirty? buf)) (%single-line-changes old-lines lines))
             ) ;changes
            ) ;
        (cond
         ((and changes (not (null? changes)))
          (%render-changed-line! screen buf term cur changes old-lines lines)
         ) ;
         ((and changes (null? changes) cur cursor-same?)
          (begin
            (screen-buffer-commit! buf lines)
            (terminal-flush term)
            #t
          ) ;begin
         ) ;
         (else (%render-full-frame! screen buf term cur lines))
        ) ;cond
      ) ;let*
    ) ;define

    (define (alt-screen-invalidate! screen)
      (%check-alt-screen screen "alt-screen-invalidate!")
      (screen-buffer-invalidate! (%alt-screen-buffer screen))
      #t
    ) ;define

    (define (alt-screen-resize-check! screen)
      (%check-alt-screen screen "alt-screen-resize-check!")
      (let ((size (terminal-size (%alt-screen-terminal screen))))
        (cond ((not (pair? size)) #f)
              (else
                (let ((last (%alt-screen-last-size screen)))
                  (cond ((equal? size last) #f)
                        ((not last) (%alt-screen-last-size-set! screen size) #f)
                        (else (%alt-screen-last-size-set! screen size)
                          (screen-buffer-invalidate! (%alt-screen-buffer screen))
                          #t
                        ) ;else
                  ) ;cond
                ) ;let
              ) ;else
        ) ;cond
      ) ;let
    ) ;define

    (define (alt-screen-refresh! screen)
      (%check-alt-screen screen "alt-screen-refresh!")
      (let* ((term (%alt-screen-terminal screen))
             (buf (%alt-screen-buffer screen))
             (lines (screen-buffer-lines buf))
            ) ;
        (screen-buffer-invalidate! buf)
        (terminal-clear term)
        (unless (null? lines)
          (alt-screen-render! screen lines)
        ) ;unless
        #t
      ) ;let*
    ) ;define

    (define (alt-screen-clear! screen)
      (%check-alt-screen screen "alt-screen-clear!")
      (let* ((term (%alt-screen-terminal screen)) (buf (%alt-screen-buffer screen)))
        (terminal-clear term)
        (screen-buffer-clear! buf)
        (terminal-flush term)
        #t
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
