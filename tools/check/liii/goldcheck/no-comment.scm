;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
;; WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

;; no-comment 规则：源代码不得出现注释。文件开头的连续注释区豁免，
;; 且该连续区内部不得夹带空行——空行同样占用 max-file-lines 行数配额，
;; 应直接提示删除以保持头部注释连续。本规则只检查源代码，跳过单元测试
;; 及 tests/ 下的夹具文件。词法跳过辅助由 internal/scan 子模块提供。

(define-library (liii goldcheck no-comment)
  (import (scheme base)
    (liii path)
    (liii string)
    (liii goldcheck path)
    (liii goldcheck no-comment internal scan)
    (liii goldcheck no-comment internal raw)
  ) ;import
  (export check-no-comment source-file?)
  (begin

    (define (source-file? file-path)
      "判断文件是否为应执行 no-comment 检查的源代码文件：跳过任意 tests/\n路径段下的文件，以及源码目录中以 -test.scm 结尾的文件。"
      (let ((norm (normalize-sep (relativize-path file-path))))
        (and (not (string-contains? norm "/tests/"))
          (not (string-starts? norm "tests/"))
          (not (string-ends? norm "-test.scm"))
        ) ;and
      ) ;let
    ) ;define

    (define (make-violation rel line kind)
      (list 'no-comment rel line kind)
    ) ;define

    ;; 状态机按字符扫描整篇源码，逐个识别注释并维护头部连续注释区。
    ;; 状态字段：
    ;;   header?         是否仍处于头部豁免区
    ;;   header-saw?     头部是否已经出现过注释
    ;;   pending-blanks  头部空行缓冲：遇到后续注释时回填为夹带空行违规
    ;;   line-start?     是否处于行首（用于判定空行）
    (define (scan src)
      (let ((len (string-length src))
            (st (cons 0 1))
            (viols '())
            (header? #t)
            (header-saw? #f)
            (pending-blanks '())
            (line-start? #t)
           ) ;
        (define (advance-line!)
          (set-cdr! st (+ (cdr st) 1))
          (set! line-start? #t)
        ) ;define
        (define (on-newline)
          (set! line-start? #t)
        ) ;define
        (define (cur-line)
          (cdr st)
        ) ;define
        (define (emit! rel-line kind)
          (set! viols (cons (make-violation #f rel-line kind) viols))
        ) ;define
        (define (flush-pending!)
          (for-each (lambda (bl) (emit! bl 'blank-between-comments)) pending-blanks)
          (set! pending-blanks '())
        ) ;define
        ;; 命中行注释：st 的 i 指向首个分号，扫描至行尾
        (define (on-line-comment!)
          (if header?
            (begin
              (set! header-saw? #t)
              (flush-pending!)
            ) ;begin
            (unless (%fmt-close-marker? src (%state-i st) len)
              (emit! (cur-line) 'line-comment)
            ) ;unless
          ) ;if
          (set-car! st (%next-newline src (%state-i st) len))
        ) ;define
        ;; 命中块注释：st 的 i 指向 #| 的 #
        (define (on-block-comment!)
          (if header?
            (begin
              (set! header-saw? #t)
              (flush-pending!)
            ) ;begin
            (emit! (cur-line) 'block-comment)
          ) ;if
          (let loop
            ((j (+ (%state-i st) 2)) (level 1))
            (cond ((>= (+ j 1) len) (set-car! st len))
                  ((and (char=? (string-ref src j) #\|) (char=? (string-ref src (+ j 1)) #\#))
                   (let ((next-level (- level 1)))
                     (if (= next-level 0) (set-car! st (+ j 2)) (loop (+ j 2) next-level))
                   ) ;let
                  ) ;
                  ((and (char=? (string-ref src j) #\#) (char=? (string-ref src (+ j 1)) #\|))
                   (loop (+ j 2) (+ level 1))
                  ) ;
                  ((char=? (string-ref src j) #\newline) (advance-line!) (loop (+ j 1) level))
                  (else (loop (+ j 1) level))
            ) ;cond
          ) ;let
        ) ;define
        (define (on-datum-comment!)
          (if (not header?) (emit! (cur-line) 'datum-comment))
          (set-car! st (+ (%state-i st) 2))
          (%skip-datum src len st on-newline)
        ) ;define
        (define (on-blank-line!)
          (if (and header? header-saw?)
            (set! pending-blanks (cons (cur-line) pending-blanks))
            (if header? (set! header-saw? #f) #f)
          ) ;if
        ) ;define
        (define (i)
          (%state-i st)
        ) ;define
        (define (ref k)
          (string-ref src k)
        ) ;define
        (let loop
          ()
          (if (>= (i) len)
            (reverse viols)
            (let ((c (ref (i))))
              (cond
               ((char=? c #\newline)
                (when line-start?
                  (on-blank-line!)
                ) ;when
                (advance-line!)
                (set-car! st (+ (i) 1))
                (loop)
               ) ;
               ((and line-start? (or (char=? c #\space) (char=? c #\tab)))
                (let ((nl (%next-newline src (i) len)))
                  (if (%blank-line? (substring src (i) nl))
                    (on-blank-line!)
                    (set! line-start? #f)
                  ) ;if
                  (set-car! st nl)
                  (loop)
                ) ;let
               ) ;
               ((char=? c #\;) (set! line-start? #f) (on-line-comment!) (loop))
               ((and (char=? c #\#) (< (+ (i) 1) len) (char=? (ref (+ (i) 1)) #\|))
                (set! line-start? #f)
                (on-block-comment!)
                (loop)
               ) ;
               ((and (char=? c #\#) (< (+ (i) 1) len) (char=? (ref (+ (i) 1)) #\;))
                (set! line-start? #f)
                (on-datum-comment!)
                (loop)
               ) ;
               ((and (char=? c #\#) (< (+ (i) 1) len) (char=? (ref (+ (i) 1)) #\"))
                (set! line-start? #f)
                (%skip-raw-string src len st on-newline)
                (loop)
               ) ;
               ((char=? c #\")
                (set! line-start? #f)
                (%skip-string src len st on-newline)
                (loop)
               ) ;
               ((and (char=? c #\#) (< (+ (i) 1) len) (char=? (ref (+ (i) 1)) #\\))
                (set! line-start? #f)
                (%skip-char-literal src len st on-newline)
                (loop)
               ) ;
               ((char=? c #\|)
                (set! line-start? #f)
                (%skip-bar-symbol src len st on-newline)
                (loop)
               ) ;
               (else (set! line-start? #f)
                 (set! header? #f)
                 (set! pending-blanks '())
                 (set-car! st (+ (i) 1))
                 (loop)
               ) ;else
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define
    (define (check-no-comment file-path)
      "检查源文件是否出现注释，并维护文件头部连续注释区豁免。返回违规\n列表；非源代码文件（tests/ 下或 -test.scm）返回 '()。"
      (if (not (source-file? file-path))
        '()
        (let* ((rel (relativize-path file-path)) (text (path-read-text (path file-path))))
          (map (lambda (v) (make-violation rel (caddr v) (cadddr v))) (scan text))
        ) ;let*
      ) ;if
    ) ;define
  ) ;begin
) ;define-library
