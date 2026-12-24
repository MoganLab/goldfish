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
(define-library (liii cmark markdown blocks)
  (import (scheme base))
  (import (liii cmark markdown util))
  (import (liii cmark markdown validate))
  (import (liii cmark markdown inline))
  (import (liii cmark markdown code))
  (import (liii cmark markdown table))
  (import (liii cmark markdown containers))
  (export render-blocks render-block)
  (begin
    (define (render-block node)
      (check-block-node node)
      (case (car node)
            ((p) (render-paragraph node))
            ((h1 h2 h3 h4 h5 h6) (render-heading node))
            ((thematic-break) '("---"))
            ((code-block) (render-code-block node))
            ((math-block) (render-math-block node))
            ((raw-block) (render-raw-block node))
            ((blockquote alert) (render-container-block node))
            ((bullet-list ordered-list) (render-container-block node))
            ((table) (render-table-block node))
            (else (md-stem-error (car node) "尚未支持的块节点类型: " (car node)))
      ) ;case
    ) ;define

    (define (render-blocks nodes)
      (append-line-lists (map render-block nodes))
    ) ;define

    (define (render-paragraph node)
      (render-paragraph-inlines (cdr node))
    ) ;define

    (define (render-heading node)
      (let* ((level (heading-level (car node)))
             (children (cdr node))
             (lines (render-paragraph-inlines children #f))
            ) ;
        (cond
         ((and (> level 0) (<= level 2) (> (length lines) 1))
          (append (render-paragraph-inlines children #t)
            (list (if (= level 1) "===" "---"))
          ) ;append
         ) ;
         ((and (> level 0) (<= level 2) (null? lines))
          (list (string-append (make-string level #\#) " "))
         ) ;
         (else
           (if (null? lines)
             (list (string-append (make-string level #\#) " "))
             (cons (string-append (make-string level #\#) " " (car lines)) (cdr lines))
           ) ;if
         ) ;else
        ) ;cond
      ) ;let*
    ) ;define

    (define (heading-level type)
      (case type
       ((h1) 1)
       ((h2) 2)
       ((h3) 3)
       ((h4) 4)
       ((h5) 5)
       ((h6) 6)
       (else (md-stem-error type "未知标题级别: " type))
      ) ;case
    ) ;define

    (define (render-code-block node)
      (let* ((info (cadr node))
             (literal (list-ref node 2))
             (fence (make-string-repeat #\` (code-fence-length literal)))
            ) ;
        (when (> (longest-char-run #\` info) 0)
          (md-stem-error 'code-block "code-block 的 info 不能包含反引号: " info)
        ) ;when
        (cons (string-append fence info)
          (append (render-literal-lines literal) (list fence))
        ) ;cons
      ) ;let*
    ) ;define

    (define (render-literal-lines literal)
      (if (string=? literal "") '() (string-split-lines literal))
    ) ;define

    (define (render-math-block node)
      (let* ((literal (cadr node)) (fence "$$"))
        (when (> (longest-char-run #\$ literal) 1)
          (md-stem-error 'math-block
            "math-block 内容包含 $$，无法安全定界: "
            literal
          ) ;md-stem-error
        ) ;when
        (cons fence (append (render-literal-lines literal) (list fence)))
      ) ;let*
    ) ;define

    (define (render-raw-block node)
      (render-literal-lines (list-ref node 2))
    ) ;define

    (define (render-container-block node)
      (render-container node render-blocks)
    ) ;define

    (define (render-table-block node)
      (render-table node)
    ) ;define
  ) ;begin
) ;define-library
