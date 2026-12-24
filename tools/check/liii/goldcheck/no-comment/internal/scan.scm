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

;; no-comment 规则的词法跳过辅助：以 (cons i line) 作为可变状态，
;; 各 skip 过程直接更新 car（位置 i）与 cdr（行号 line），并在跨行时
;; 调用传入的 on-newline 回调（用于主模块同步行首标志）。datum 注释
;; 内部的嵌套块注释与 datum 由本模块吸收，不交回主状态机分派。

(define-library (liii goldcheck no-comment internal scan)
  (import (scheme base) (liii string) (liii goldcheck no-comment internal raw))
  (export %state-i %state-line %set-state-i! %set-state-line!
    %advance-state-line! %next-newline %blank-line? %delimiter? %skip-string
    %skip-char-literal %skip-list %skip-bracket %skip-atom %skip-bar-symbol
    %absorb-block %skip-datum %fmt-close-marker?
  ) ;export
  (begin

    (define (%state-i st)
      (car st)
    ) ;define
    (define (%state-line st)
      (cdr st)
    ) ;define
    (define (%set-state-i! st v)
      (set-car! st v)
    ) ;define
    (define (%set-state-line! st v)
      (set-cdr! st v)
    ) ;define
    (define (%advance-state-line! st)
      (set-cdr! st (+ (cdr st) 1))
    ) ;define

    (define (%next-newline src i len)
      (let loop
        ((j i))
        (if (>= j len) len (if (char=? (string-ref src j) #\newline) j (loop (+ j 1))))
      ) ;let
    ) ;define

    ;; 判断位于 src 位置 semi 的行注释是否为 gf fmt 生成的右括号行尾标记。
    ;; gf fmt 在多行列表闭合时输出形如 "<缩进>) ;tag-name" 的行，其中 tag-name
    ;; 是 opener 关键字（如 define/let/if/begin）或空字符串。这类标记由格式化器
    ;; 自动维护，不属本规则禁止的解释性注释，故予以豁免。判据：从分号向前回溯，
    ;; 跳过空白后必须紧邻 )，且继续向前到行首只允许 ) 与空白；从分号向后到行尾，
    ;; 只允许 Scheme 标识符字符（不含空白）或为空。
    (define %ident-chars
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-!*?<>+/=_~."
    ) ;define
    (define (%fmt-close-marker? src semi len)
      (define (ident-char? c)
        (let loop
          ((k 0) (n (string-length %ident-chars)))
          (if (>= k n) #f (if (char=? c (string-ref %ident-chars k)) #t (loop (+ k 1) n)))
        ) ;let
      ) ;define
      (let ((back-ok
              (let loop-back
                ((k (- semi 1)))
                (cond ((< k 0) #f)
                      ((char=? (string-ref src k) #\newline) #f)
                      ((or (char=? (string-ref src k) #\space) (char=? (string-ref src k) #\tab))
                       (loop-back (- k 1))
                      ) ;
                      ((char=? (string-ref src k) #\))
                       (let loop-back2
                         ((m (- k 1)))
                         (cond
                          ((or (< m 0) (char=? (string-ref src m) #\newline)) #t)
                          ((or (char=? (string-ref src m) #\space) (char=? (string-ref src m) #\tab))
                           (loop-back2 (- m 1))
                          ) ;
                          ((char=? (string-ref src m) #\)) (loop-back2 (- m 1)))
                          (else #f)
                         ) ;cond
                       ) ;let
                      ) ;
                      (else #f)
                ) ;cond
              ) ;let
            ) ;back-ok
           ) ;
        (and back-ok
          (let ((eol (%next-newline src (+ semi 1) len)))
            (let loop-fwd
              ((k (+ semi 1)))
              (if (>= k eol)
                #t
                (let ((c (string-ref src k)))
                  (if (ident-char? c) (loop-fwd (+ k 1)) #f)
                ) ;let
              ) ;if
            ) ;let
          ) ;let
        ) ;and
      ) ;let
    ) ;define

    (define (%blank-line? s)
      (let ((len (string-length s)))
        (let loop
          ((i 0))
          (if (>= i len)
            #t
            (let ((c (string-ref s i)))
              (if (or (char=? c #\space) (char=? c #\tab)) (loop (+ i 1)) #f)
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (%delimiter? c)
      (or (char=? c #\space)
        (char=? c #\tab)
        (char=? c #\newline)
        (char=? c #\return)
        (char=? c #\()
        (char=? c #\))
        (char=? c #\[)
        (char=? c #\])
        (char=? c #\;)
        (char=? c #\")
        (char=? c #\|)
      ) ;or
    ) ;define

    ;; 双引号字符串，st 的 i 指向起始 "
    (define (%skip-string src len st on-newline)
      (let loop
        ((j (+ (%state-i st) 1)) (escaped #f))
        (cond ((>= j len) (%set-state-i! st len))
              (escaped (loop (+ j 1) #f))
              ((char=? (string-ref src j) #\\) (loop (+ j 1) #t))
              ((char=? (string-ref src j) #\") (%set-state-i! st (+ j 1)))
              ((char=? (string-ref src j) #\newline)
               (%advance-state-line! st)
               (on-newline)
               (loop (+ j 1) #f)
              ) ;
              (else (loop (+ j 1) #f))
        ) ;cond
      ) ;let
    ) ;define

    ;; 字符字面量 #\X，st 的 i 指向 #；命名/十六进制写法整体跳过
    (define (%skip-char-literal src len st on-newline)
      (let ((i (%state-i st)))
        (if (< (+ i 2) len)
          (let ((d (+ i 2)))
            (if (%delimiter? (string-ref src d))
              (%set-state-i! st (+ i 3))
              (let loop
                ((j (+ i 3)))
                (if (>= j len)
                  (%set-state-i! st len)
                  (let ((c (string-ref src j)))
                    (cond ((char=? c #\newline)
                           (%advance-state-line! st)
                           (on-newline)
                           (%set-state-i! st (+ j 1))
                          ) ;
                          ((%delimiter? c) (%set-state-i! st j))
                          (else (loop (+ j 1)))
                    ) ;cond
                  ) ;let
                ) ;if
              ) ;let
            ) ;if
          ) ;let
          (%set-state-i! st len)
        ) ;if
      ) ;let
    ) ;define

    ;; 列表 (...)，st 的 i 指向 (；统计括号深度，跳过内部串/字符字面量
    (define (%skip-list src len st on-newline)
      (let loop
        ((j (+ (%state-i st) 1)) (depth 1))
        (cond ((>= j len) (%set-state-i! st len))
              ((char=? (string-ref src j) #\() (loop (+ j 1) (+ depth 1)))
              ((char=? (string-ref src j) #\))
               (let ((nd (- depth 1)))
                 (if (= nd 0) (%set-state-i! st (+ j 1)) (loop (+ j 1) nd))
               ) ;let
              ) ;
              ((char=? (string-ref src j) #\")
               (%set-state-i! st j)
               (%skip-string src len st on-newline)
               (loop (%state-i st) depth)
              ) ;
              ((and (char=? (string-ref src j) #\#)
                 (< (+ j 1) len)
                 (char=? (string-ref src (+ j 1)) #\\)
               ) ;and
               (%set-state-i! st j)
               (%skip-char-literal src len st on-newline)
               (loop (%state-i st) depth)
              ) ;
              ((char=? (string-ref src j) #\newline)
               (%advance-state-line! st)
               (on-newline)
               (loop (+ j 1) depth)
              ) ;
              (else (loop (+ j 1) depth))
        ) ;cond
      ) ;let
    ) ;define
    (define (%skip-bracket src len st on-newline)
      (let loop
        ((j (+ (%state-i st) 1)) (depth 1))
        (cond ((>= j len) (%set-state-i! st len))
              ((char=? (string-ref src j) #\[) (loop (+ j 1) (+ depth 1)))
              ((char=? (string-ref src j) #\])
               (let ((nd (- depth 1)))
                 (if (= nd 0) (%set-state-i! st (+ j 1)) (loop (+ j 1) nd))
               ) ;let
              ) ;
              ((char=? (string-ref src j) #\")
               (%set-state-i! st j)
               (%skip-string src len st on-newline)
               (loop (%state-i st) depth)
              ) ;
              ((char=? (string-ref src j) #\newline)
               (%advance-state-line! st)
               (on-newline)
               (loop (+ j 1) depth)
              ) ;
              (else (loop (+ j 1) depth))
        ) ;cond
      ) ;let
    ) ;define

    ;; 原子：扫描到下一个分隔符或 # 之前
    (define (%skip-atom src len st)
      (let loop
        ((j (%state-i st)))
        (if (>= j len)
          (%set-state-i! st len)
          (let ((c (string-ref src j)))
            (if (or (%delimiter? c) (char=? c #\#)) (%set-state-i! st j) (loop (+ j 1)))
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    ;; |...| 符号，st 的 i 指向起始 |
    (define (%skip-bar-symbol src len st on-newline)
      (let loop
        ((j (+ (%state-i st) 1)) (escaped #f))
        (cond ((>= j len) (%set-state-i! st len))
              (escaped (loop (+ j 1) #f))
              ((char=? (string-ref src j) #\\) (loop (+ j 1) #t))
              ((char=? (string-ref src j) #\|) (%set-state-i! st (+ j 1)))
              ((char=? (string-ref src j) #\newline)
               (%advance-state-line! st)
               (on-newline)
               (loop (+ j 1) escaped)
              ) ;
              (else (loop (+ j 1) escaped))
        ) ;cond
      ) ;let
    ) ;define

    ;; 吸收一个块注释（datum 内部嵌套用），st 的 i 指向 #|
    (define (%absorb-block src len st on-newline)
      (let loop
        ((j (+ (%state-i st) 2)) (level 1))
        (cond ((>= (+ j 1) len) (%set-state-i! st len))
              ((and (char=? (string-ref src j) #\|) (char=? (string-ref src (+ j 1)) #\#))
               (let ((nl (- level 1)))
                 (if (= nl 0) (%set-state-i! st (+ j 2)) (loop (+ j 2) nl))
               ) ;let
              ) ;
              ((and (char=? (string-ref src j) #\#) (char=? (string-ref src (+ j 1)) #\|))
               (loop (+ j 2) (+ level 1))
              ) ;
              ((char=? (string-ref src j) #\newline)
               (%advance-state-line! st)
               (on-newline)
               (loop (+ j 1) level)
              ) ;
              (else (loop (+ j 1) level))
        ) ;cond
      ) ;let
    ) ;define
    (define (%skip-datum src len st on-newline)
      (let loop
        ()
        (if (>= (%state-i st) len)
          #f
          (let ((c (string-ref src (%state-i st))))
            (cond
             ((or (char=? c #\space) (char=? c #\tab) (char=? c #\return))
              (%set-state-i! st (+ (%state-i st) 1))
              (loop)
             ) ;
             ((char=? c #\newline)
              (%advance-state-line! st)
              (on-newline)
              (%set-state-i! st (+ (%state-i st) 1))
              (loop)
             ) ;
             ((and (char=? c #\#)
                (< (+ (%state-i st) 1) len)
                (char=? (string-ref src (+ (%state-i st) 1)) #\;)
              ) ;and
              (%set-state-i! st (+ (%state-i st) 2))
              (%skip-datum src len st on-newline)
             ) ;
             ((and (char=? c #\#)
                (< (+ (%state-i st) 1) len)
                (char=? (string-ref src (+ (%state-i st) 1)) #\|)
              ) ;and
              (%absorb-block src len st on-newline)
             ) ;
             ((char=? c #\") (%skip-string src len st on-newline))
             ((and (char=? c #\#)
                (< (+ (%state-i st) 1) len)
                (char=? (string-ref src (+ (%state-i st) 1)) #\\)
              ) ;and
              (%skip-char-literal src len st on-newline)
             ) ;
             ((char=? c #\() (%skip-list src len st on-newline))
             ((char=? c #\[) (%skip-bracket src len st on-newline))
             (else (%skip-atom src len st))
            ) ;cond
          ) ;let
        ) ;if
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
