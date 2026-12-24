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
(define-library (liii tui editor handle)
  (export editor-handle-input)
  (import (scheme base)
    (scheme write)
    (liii base)
    (liii list)
    (liii unicode)
    (liii tui component)
    (liii tui editor history)
    (liii tui editor buffer)
    (liii tui editor cursor)
    (liii tui editor kill)
    (liii tui editor state)
    (liii tui editor viewport)
    (liii tui editor paste)
    (liii tui editor undo)
  ) ;import
  (begin

    (define (%apply-edit! data comp buf on-ch thunk)
      (let* ((snap (%editor-snapshot data)) (res (thunk)))
        (when res
          (%ed-undo-stack-set! data (cons snap (%ed-undo-stack data)))
          (%ed-last-action-set! data #f)
        ) ;when
        (when (and res (procedure? on-ch))
          (on-ch comp (buffer-text buf))
        ) ;when
        res
      ) ;let*
    ) ;define

    (define (%load-history! data buf comp on-ch text push-undo?)
      (when text
        (when push-undo?
          (%ed-undo-stack-set! data (cons (%editor-snapshot data) (%ed-undo-stack data)))
          (%ed-last-action-set! data #f)
        ) ;when
        (paste-registry-clear! (%ed-pastes data))
        (buffer-set-text! buf text)
        (buffer-move-end! buf)
        (when (procedure? on-ch)
          (on-ch comp text)
        ) ;when
      ) ;when
      (if text #t #f)
    ) ;define

    (define (%editor-first-line? buf)
      (= (buffer-row buf) 0)
    ) ;define

    (define (%editor-last-line? buf)
      (= (buffer-row buf) (- (length (buffer-lines buf)) 1))
    ) ;define

    (define (%editor-empty? buf)
      (and (= (length (buffer-lines buf)) 1) (string=? (car (buffer-lines buf)) ""))
    ) ;define

    (define (%handle-paste! comp data buf on-ch text)
      (let ((clean (%paste-normalize text)))
        (if (string=? clean "")
          #t
          (begin
            (let ((snap (%editor-snapshot data)))
              (if (%paste-large? clean)
                (buffer-insert-text! buf (paste-registry-add! (%ed-pastes data) clean))
                (buffer-insert-text! buf clean)
              ) ;if
              (%ed-undo-stack-set! data (cons snap (%ed-undo-stack data)))
              (%ed-last-action-set! data #f)
            ) ;let
            (when (procedure? on-ch)
              (on-ch comp (buffer-text buf))
            ) ;when
            #t
          ) ;begin
        ) ;if
      ) ;let
    ) ;define

    (define (%current-line buf)
      (list-ref (buffer-lines buf) (buffer-row buf))
    ) ;define

    (define (%remove-span! buf start end)
      (let* ((lines (buffer-lines buf))
             (r (buffer-row buf))
             (line (list-ref lines r))
             (len (utf8-string-length line))
             (before (if (<= start 0) "" (utf8-substring line 0 start)))
             (after (if (>= end len) "" (utf8-substring line end len)))
             (new-line (string-append before after))
            ) ;
        (buffer-lines-set! buf (%replace-line lines r new-line))
        #t
      ) ;let*
    ) ;define

    (define (%try-backspace-marker! comp data buf on-ch)
      (let* ((reg (%ed-pastes data))
             (line (%current-line buf))
             (col (buffer-col buf))
             (span (paste-marker-at-end reg line col))
            ) ;
        (when span
          (let ((snap (%editor-snapshot data)))
            (%remove-span! buf (cdr span) col)
            (paste-registry-remove! reg (car span))
            (buffer-col-set! buf (min (cdr span) (utf8-string-length (%current-line buf))))
            (%ed-undo-stack-set! data (cons snap (%ed-undo-stack data)))
            (%ed-last-action-set! data #f)
            (when (procedure? on-ch)
              (on-ch comp (buffer-text buf))
            ) ;when
          ) ;let
        ) ;when
        (if span #t #f)
      ) ;let*
    ) ;define

    (define (%try-delete-marker! comp data buf on-ch)
      (let* ((reg (%ed-pastes data))
             (line (%current-line buf))
             (col (buffer-col buf))
             (span (paste-marker-at-start reg line col))
            ) ;
        (when span
          (let ((snap (%editor-snapshot data)))
            (%remove-span! buf col (cdr span))
            (paste-registry-remove! reg (car span))
            (%ed-undo-stack-set! data (cons snap (%ed-undo-stack data)))
            (%ed-last-action-set! data #f)
            (when (procedure? on-ch)
              (on-ch comp (buffer-text buf))
            ) ;when
          ) ;let
        ) ;when
        (if span #t #f)
      ) ;let*
    ) ;define

    (define (%editor-up-move-home? buf hist multi?)
      (and multi?
        (not (or (%editor-empty? buf) (history-index hist) (= (buffer-col buf) 0)))
      ) ;and
    ) ;define

    (define (%editor-up! data buf comp on-ch hist multi?)
      (if (%editor-first-line? buf)
        (if (%editor-up-move-home? buf hist multi?)
          (buffer-move-home! buf)
          (let ((entering? (not (history-index hist))))
            (%load-history! data
              buf
              comp
              on-ch
              (history-prev hist (paste-expand (%ed-pastes data) (buffer-text buf)))
              entering?
            ) ;%load-history!
          ) ;let
        ) ;if
        (buffer-move-up! buf)
      ) ;if
    ) ;define

    (define (%editor-down! data buf comp on-ch hist)
      (if (and (history-index hist) (%editor-last-line? buf))
        (%load-history! data
          buf
          comp
          on-ch
          (history-next hist (paste-expand (%ed-pastes data) (buffer-text buf)))
          #f
        ) ;%load-history!
        (if (%editor-last-line? buf) (buffer-move-end! buf) (buffer-move-down! buf))
      ) ;if
    ) ;define

    (define (%editor-submit! data buf comp on-sub hist)
      (let ((txt (paste-expand (%ed-pastes data) (buffer-text buf))))
        (history-push! hist txt)
        (when (procedure? on-sub)
          (on-sub comp txt)
        ) ;when
        (%editor-undo-clear! data)
        #t
      ) ;let
    ) ;define

    (define (editor-handle-input comp key)
      (let* ((data (component-data comp))
             (buf (%ed-buffer data))
             (hist (%ed-history data))
             (multi? (%ed-multiline? data))
             (submit-on-enter? (%ed-submit-on-enter? data))
             (on-ch (%ed-on-change data))
             (on-sub (%ed-on-submit data))
            ) ;
        (let ((res
                (cond ((eq? key 'ctrl-z) (%editor-undo! comp data) #t)
                      ((or (eq? key 'left) (eq? key 'ctrl-b)) (buffer-move-left! buf))
                      ((or (eq? key 'right) (eq? key 'ctrl-f)) (buffer-move-right! buf))
                      ((or (eq? key 'home) (eq? key 'ctrl-a)) (buffer-move-home! buf))
                      ((or (eq? key 'end) (eq? key 'ctrl-e)) (buffer-move-end! buf))
                      ((or (eq? key 'ctrl-left) (eq? key 'alt-b) (eq? key 'alt-left))
                       (buffer-move-word-left! buf)
                      ) ;
                      ((or (eq? key 'ctrl-right) (eq? key 'alt-f) (eq? key 'alt-right))
                       (buffer-move-word-right! buf)
                      ) ;
                      ((or (eq? key 'up) (eq? key 'ctrl-p))
                       (%editor-up! data buf comp on-ch hist multi?)
                      ) ;
                      ((or (eq? key 'down) (eq? key 'ctrl-n))
                       (%editor-down! data buf comp on-ch hist)
                      ) ;
                      ((or (eq? key 'backspace) (eq? key 'ctrl-h))
                       (or (%try-backspace-marker! comp data buf on-ch)
                         (%apply-edit! data comp buf on-ch (lambda () (buffer-backspace! buf)))
                       ) ;or
                      ) ;
                      ((or (eq? key 'delete) (eq? key 'ctrl-d))
                       (or (%try-delete-marker! comp data buf on-ch)
                         (%apply-edit! data comp buf on-ch (lambda () (buffer-delete! buf)))
                       ) ;or
                      ) ;
                      ((eq? key 'ctrl-k)
                       (%apply-edit! data comp buf on-ch (lambda () (buffer-kill-line-right! buf)))
                      ) ;
                      ((eq? key 'ctrl-u)
                       (%apply-edit! data comp buf on-ch (lambda () (buffer-kill-line-left! buf)))
                      ) ;
                      ((or (eq? key 'ctrl-w) (eq? key 'alt-backspace))
                       (%apply-edit! data comp buf on-ch (lambda () (buffer-kill-word-left! buf)))
                      ) ;
                      ((eq? key 'ctrl-t)
                       (%apply-edit! data comp buf on-ch (lambda () (buffer-transpose-chars! buf)))
                      ) ;
                      ((or (eq? key 'shift-enter) (eq? key 'ctrl-enter) (eq? key 'ctrl-j))
                       (if multi?
                         (%apply-edit! data comp buf on-ch (lambda () (buffer-newline! buf)))
                         #f
                       ) ;if
                      ) ;
                      ((eq? key 'enter)
                       (if submit-on-enter?
                         (%editor-submit! data buf comp on-sub hist)
                         (if multi?
                           (%apply-edit! data comp buf on-ch (lambda () (buffer-newline! buf)))
                           #f
                         ) ;if
                       ) ;if
                      ) ;
                      ((and (string? key) (%bracketed-paste? key))
                       (%handle-paste! comp data buf on-ch (%bracketed-paste-content key))
                      ) ;
                      ((string? key)
                       (%editor-undo-type! data key)
                       (buffer-insert-string! buf key)
                       (when (procedure? on-ch)
                         (on-ch comp (buffer-text buf))
                       ) ;when
                       #t
                      ) ;
                      ((char? key)
                       (%editor-undo-type! data (string key))
                       (buffer-insert-char! buf key)
                       (when (procedure? on-ch)
                         (on-ch comp (buffer-text buf))
                       ) ;when
                       #t
                      ) ;
                      (else #f)
                ) ;cond
              ) ;res
             ) ;
          (%ed-sync-viewport! data 0)
          res
        ) ;let
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
