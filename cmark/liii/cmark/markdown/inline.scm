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
(define-library (liii cmark markdown inline)
  (import (scheme base))
  (import (scheme char))
  (import (liii cmark markdown util))
  (import (liii cmark markdown validate))
  (import (liii cmark markdown text))
  (import (liii cmark markdown code))
  (import (only (liii cmark text) string-join string-prefix? string-index))
  (export render-inlines render-inlines-at-line-start render-table-cell-inlines
    render-image-alt-items render-paragraph-inlines
  ) ;export
  (begin

    (define (render-inlines items)
      (%render-inline-items items 'normal)
    ) ;define

    (define (render-inlines-at-line-start items)
      (%render-inline-items items 'line-start)
    ) ;define

    (define (render-table-cell-inlines items)
      (%render-inline-items items 'table-cell)
    ) ;define

    (define (render-image-alt-items items)
      (apply string-append
        (map
          (lambda (item)
            (cond ((string? item) (escape-image-alt-plain-text item))
                  ((and (pair? item) (eq? (car item) 'math-inline)) (render-math-inline item))
                  ((and (pair? item) (eq? (car item) 'emoji)) (render-emoji item))
                  (else (md-stem-error 'image "图片替代文本中出现了非法节点: " item)
                  ) ;else
            ) ;cond
          ) ;lambda
          items
        ) ;map
      ) ;apply
    ) ;define

    (define (render-paragraph-inlines items . maybe-first-line-start?)
      (let ((first-line-start? (if (null? maybe-first-line-start?) #t (car maybe-first-line-start?))
            ) ;first-line-start?
           ) ;
        (string-split-lines (apply string-append (%render-paragraph-loop items first-line-start? '() ""))
        ) ;string-split-lines
      ) ;let
    ) ;define

    (define (%render-paragraph-loop rem line-start? acc prev)
      (cond ((null? rem) (reverse acc))
            (else
              (let* ((node (car rem))
                     (next (and (pair? (cdr rem)) (cadr rem)))
                     (r (%render-paragraph-item node line-start? prev next))
                    ) ;
                (%render-paragraph-loop (cdr rem)
                  (if (cdr r) #t (and line-start? (string=? (car r) "")))
                  (cons (car r) acc)
                  (if (cdr r) "" (car r))
                ) ;%render-paragraph-loop
              ) ;let*
            ) ;else
      ) ;cond
    ) ;define

    (define (%render-paragraph-item node line-start? prev next)
      (when (pair? node)
        (check-inline-node node)
      ) ;when
      (let ((is-break (and (pair? node) (memq (car node) '(soft-break line-break)))))
        (if is-break
          (cons
            (if line-start? "" (if (eq? (car node) 'line-break) "  \n" "\n"))
            #t
          ) ;cons
          (cons (%render-inline-item-state node
                  (if line-start? 'paragraph-line-start 'paragraph)
                  '(* ** _ __)
                  prev
                  next
                ) ;%render-inline-item-state
            #f
          ) ;cons
        ) ;if
      ) ;let
    ) ;define

    (define (%render-inline-items items context)
      (%render-inline-items-state items context '(* ** _ __))
    ) ;define

    (define (%render-inline-items-state items context delims)
      (apply string-append
        (let loop
          ((rem items) (first? #t) (line-start? #f) (acc '()) (prev ""))
          (cond ((null? rem) (reverse acc))
                (else
                  (let* ((item-context
                           (cond ((and (or first? line-start?) (eq? context 'line-start)) 'line-start)
                                 ((eq? context 'table-cell) 'table-cell)
                                 ((eq? context 'line-start) 'normal)
                                 (else context)
                           ) ;cond
                         ) ;item-context
                         (next (if (pair? (cdr rem)) (cadr rem) #f))
                         (rendered (%render-inline-item-state (car rem) item-context delims prev next))
                        ) ;
                    (loop (cdr rem)
                      #f
                      (and (eq? context 'line-start) (or first? line-start?) (string=? rendered ""))
                      (cons rendered acc)
                      rendered
                    ) ;loop
                  ) ;let*
                ) ;else
          ) ;cond
        ) ;let
      ) ;apply
    ) ;define

    (define (%render-inline-item item context)
      (%render-inline-item-state item context '(* ** _ __) "" #f)
    ) ;define

    (define (%render-inline-item-state item context delims prev next)
      (cond
       ((string? item)
        (let ((escaped (case context
                        ((line-start paragraph-line-start) (escape-text-at-line-start item))
                        ((table-cell) (escape-table-cell-text item))
                        (else (escape-text item))
                       ) ;case
              ) ;escaped
             ) ;

          (escape-bang-before-link-text escaped next)
        ) ;let
       ) ;

       ((pair? item)
        (check-inline-node item)
        (case (car item)
              ((em) (%render-emphasis item context delims prev next))
              ((strong) (%render-strong item context delims prev next))
              ((strikeout) (%render-strikeout item context prev next))
              ((code) (%render-code-span item context))
              ((soft-break) (if (paragraph-line-context? context) "\n" " "))
              ((line-break) (if (paragraph-line-context? context) "  \n" "  "))
              ((link) (%render-link item context))
              ((image) (%render-image item))
              ((math-inline) (render-math-inline item))
              ((raw-inline) (%render-raw-inline item))
              ((emoji) (render-emoji item))
              (else (md-stem-error (car item) "未知行内节点类型: " (car item)))
        ) ;case
       ) ;
       (else (md-stem-error 'md-stem "行内内容项必须是字符串或节点: " item)
       ) ;else
      ) ;cond
    ) ;define

    (define (paragraph-line-context? context)
      (and (symbol? context)
        (or (eq? context 'paragraph-line-start) (eq? context 'paragraph))
      ) ;and
    ) ;define

    (define (render-emphasis-inner item context)
      (let ((inner-context (if (paragraph-line-context? context) 'paragraph 'normal)))
        (%render-inline-items-state (cdr item) inner-context '(* ** _ __))
      ) ;let
    ) ;define

    (define (choose-em-delim inner prev next)
      (let ((star-run (trailing-run inner #\*))
            (under-run (trailing-run inner #\_))
            (prev-tail (char-at prev (- (string-length prev) 1)))
            (next-head (next-first-char next))
           ) ;
        (define (star-ok?)
          (and (not (eq? prev-tail #\*)) (or (= star-run 0) (>= star-run 2)))
        ) ;define
        (define (under-ok?)
          (and (not (eq? prev-tail #\_))
            (or (= under-run 0) (>= under-run 2))
            (or (not prev-tail) (not (word-char? prev-tail)))
            (or (not next-head) (not (word-char? next-head)))
          ) ;and
        ) ;define
        (cond ((star-ok?) "*")
              ((under-ok?) "_")
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (choose-strong-delim inner prev next)
      (let ((star-run (trailing-run inner #\*))
            (under-run (trailing-run inner #\_))
            (prev-tail (char-at prev (- (string-length prev) 1)))
            (next-head (next-first-char next))
           ) ;
        (define (star-ok?)
          (and (not (eq? prev-tail #\*)) (= star-run 0))
        ) ;define
        (define (under-ok?)
          (and (not (eq? prev-tail #\_))
            (or (= under-run 0) (>= under-run 2))
            (or (not prev-tail) (not (word-char? prev-tail)))
            (or (not next-head) (not (word-char? next-head)))
          ) ;and
        ) ;define
        (cond ((star-ok?) "**")
              ((under-ok?) "__")
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (trailing-run str ch)
      (let loop
        ((i (- (string-length str) 1)) (n 0))
        (cond ((< i 0) n)
              ((char=? (string-ref str i) ch) (loop (- i 1) (+ n 1)))
              (else n)
        ) ;cond
      ) ;let
    ) ;define

    (define (next-first-char next)
      (cond ((not next) #f)
            ((string? next) (char-at next 0))
            (else #f)
      ) ;cond
    ) ;define

    (define (word-char? ch)
      (or (char-alphabetic? ch) (char-numeric? ch))
    ) ;define

    (define (char-at str i)
      (if (or (< i 0) (>= i (string-length str))) #f (string-ref str i))
    ) ;define

    (define (escape-bang-before-link-text escaped next)
      (if
        (and (char-at escaped (- (string-length escaped) 1))
          (pair? next)
          (eq? (car next) 'link)
          (char=? (char-at escaped (- (string-length escaped) 1)) #\!)
        ) ;and
        (string-append (substring escaped 0 (- (string-length escaped) 1)) "\\!")
        escaped
      ) ;if
    ) ;define

    (define (%render-emphasis item context delims prev next)
      (let* ((inner (render-emphasis-inner item context))
             (delim (choose-em-delim inner prev next))
            ) ;
        (if delim
          (string-append delim inner delim)
          (md-stem-error 'em
            "强调内容首尾与定界符冲突，无法安全往返: "
            inner
          ) ;md-stem-error
        ) ;if
      ) ;let*
    ) ;define

    (define (%render-strong item context delims prev next)
      (let* ((inner (render-emphasis-inner item context))
             (delim (choose-strong-delim inner prev next))
            ) ;
        (if delim
          (string-append delim inner delim)
          (md-stem-error 'strong
            "粗体内容首尾与定界符冲突，无法安全往返: "
            inner
          ) ;md-stem-error
        ) ;if
      ) ;let*
    ) ;define

    (define (%render-strikeout item context prev next)
      (let ((prev-tail (char-at prev (- (string-length prev) 1))))
        (if (eq? prev-tail #\~)
          (md-stem-error 'strikeout
            "相邻删除线定界游程冲突，无法安全往返: "
            prev
          ) ;md-stem-error
          (string-append "~~"
            (%render-inline-items-state (cdr item)
              (if (paragraph-line-context? context) 'paragraph 'normal)
              '(* ** _ __)
            ) ;%render-inline-items-state
            "~~"
          ) ;string-append
        ) ;if
      ) ;let
    ) ;define

    (define (%render-code-span item context)
      (let* ((literal (cadr item))
             (delim (code-span-delimiter literal))
             (content (code-span-content literal))
             (content* (if (eq? context 'table-cell) (escape-table-cell-pipes content) content)
             ) ;content*
            ) ;
        (string-append delim content* delim)
      ) ;let*
    ) ;define

    (define (escape-table-cell-pipes str)
      (let ((len (string-length str)))
        (let loop
          ((i 0) (parts '()))
          (if (>= i len)
            (string-join (reverse parts) "")
            (let ((ch (string-ref str i)))
              (if (char=? ch #\|)
                (loop (+ i 1) (cons "\\|" parts))
                (loop (+ i 1) (cons (string ch) parts))
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (link-autolink? url title children)
      (and (string=? title "")
        (> (string-length url) 0)
        (all-strings? children)
        (let ((text (apply string-append children)))
          (cond
           ((string-prefix? "mailto:" url)
            (and (> (string-length url) 7)
              (let ((rest (substring url 7 (string-length url))))
                (and (string=? rest text) (autolink-email? rest))
              ) ;let
            ) ;and
           ) ;
           ((string=? url text) (autolink-scheme-url? url))
           (else #f)
          ) ;cond
        ) ;let
      ) ;and
    ) ;define

    (define (all-strings? lst)
      (let loop
        ((rem lst))
        (cond ((null? rem) #t)
              ((string? (car rem)) (loop (cdr rem)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (autolink-scheme-url? url)
      (let ((len (string-length url)))
        (and (> len 0)
          (autolink-no-forbidden-chars? url)
          (let loop
            ((i 0) (phase 'scheme))
            (cond
             ((= i len) (and (eq? phase 'rest) (> (- i 1) 0)))
             ((eq? phase 'scheme)
              (let ((ch (string-ref url i)))
                (cond ((and (= i 0) (char-alphabetic? ch)) (loop (+ i 1) 'scheme))
                      ((char=? ch #\:) (and (> i 0) (loop (+ i 1) 'rest)))
                      ((or (char-alphabetic? ch) (char-numeric? ch) (memq ch '(#\+
                                                                               #\.
                                                                               #\-)))
                       (loop (+ i 1) 'scheme)
                      ) ;
                      (else #f)
                ) ;cond
              ) ;let
             ) ;
             (else (loop (+ i 1) 'rest))
            ) ;cond
          ) ;let
        ) ;and
      ) ;let
    ) ;define

    (define (autolink-email? str)
      (let ((len (string-length str)) (at (string-index str #\@ 0)))
        (and at
          (> at 0)
          (< at (- len 1))
          (autolink-no-forbidden-chars? str)
          (not (string-index str #\@ (+ at 1) len))
        ) ;and
      ) ;let
    ) ;define

    (define (autolink-no-forbidden-chars? str)
      (let ((len (string-length str)))
        (let loop
          ((i 0))
          (cond ((= i len) #t)
                (else
                  (let ((ch (string-ref str i)))
                    (if (or (char-whitespace? ch) (char-control? ch) (memq ch '(#\<
                                                                                #\>
                                                                                #\\)))
                      #f
                      (loop (+ i 1))
                    ) ;if
                  ) ;let
                ) ;else
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (char-control? ch)
      (or (char=? ch #\newline)
        (char=? ch #\return)
        (char=? ch #\tab)
        (char<? ch #\space)
      ) ;or
    ) ;define

    (define (%render-link item context)
      (let ((url (cadr item)) (title (list-ref item 2)) (children (cdddr item)))
        (if (link-autolink? url title children)
          (let ((autolink-label (if (string-prefix? "mailto:" url) (substring url 7 (string-length url)) url)
                ) ;autolink-label
               ) ;
            (string-append "<" (escape-autolink-destination autolink-label) ">")
          ) ;let
          (string-append "["
            (%render-inline-items children 'normal)
            "]("
            (escape-link-destination url)
            (if (string=? title "") "" (string-append " \"" (escape-link-title title) "\""))
            ")"
          ) ;string-append
        ) ;if
      ) ;let
    ) ;define

    (define (escape-autolink-destination url)
      (%escape-chars-in url '(#\< #\> #\\))
    ) ;define

    (define (%render-image item)
      (let ((url (cadr item)) (title (list-ref item 2)) (alt (cdddr item)))
        (string-append "!["
          (render-image-alt-items alt)
          "]("
          (escape-link-destination url)
          (if (string=? title "") "" (string-append " \"" (escape-link-title title) "\""))
          ")"
        ) ;string-append
      ) ;let
    ) ;define

    (define (escape-link-destination url)
      (cond ((string=? url "") "")
            ((string-index-of-any url %destination-wrapped-chars)
             (string-append "<" (%escape-destination-inside url) ">")
            ) ;
            (else (%escape-destination-parens url))
      ) ;cond
    ) ;define

    (define %destination-wrapped-chars '(#\space #\< #\>))

    (define (%escape-destination-inside url)
      (%escape-chars-in url '(#\< #\> #\\))
    ) ;define

    (define (%escape-destination-parens url)
      (%escape-chars-in url '(#\( #\)))
    ) ;define

    (define (escape-link-title title)
      (%escape-chars-in title '(#\" #\\))
    ) ;define

    (define (render-math-inline item)
      (let ((literal (cadr item)))
        (if (> (longest-char-run #\$ literal) 0)
          (string-append "\\(" literal "\\)")
          (string-append "$" literal "$")
        ) ;if
      ) ;let
    ) ;define

    (define (%render-raw-inline item)
      (list-ref item 2)
    ) ;define

    (define (render-emoji item)
      (string-append ":" (cadr item) ":")
    ) ;define

    (define (string-index-of-any str chars)
      (let ((len (string-length str)))
        (let loop
          ((i 0))
          (cond ((>= i len) #f)
                ((memq (string-ref str i) chars) i)
                (else (loop (+ i 1)))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (%escape-chars-in str chars)
      (let ((len (string-length str)))
        (let loop
          ((i 0) (parts '()))
          (if (>= i len)
            (string-join (reverse parts) "")
            (let ((ch (string-ref str i)))
              (if (memq ch chars)
                (loop (+ i 1) (cons (string-append "\\" (string ch)) parts))
                (loop (+ i 1) (cons (string ch) parts))
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
