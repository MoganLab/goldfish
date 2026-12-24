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
(define-library (liii tui text-width core)
  (export %match-ansi-csi %match-ansi-osc %match-ansi %codepoint-width
    %is-sgr-reset? strip-ansi display-width display-width-prefix
  ) ;export
  (import (scheme base) (liii base) (liii error) (liii unicode))
  (begin

    (define (%match-ansi-csi bv i len)
      (if
        (and (< (+ i 1) len)
          (= (bytevector-u8-ref bv i) 27)
          (= (bytevector-u8-ref bv (+ i 1)) 91)
        ) ;and
        (let loop
          ((j (+ i 2)))
          (if (>= j len)
            #f
            (let ((b (bytevector-u8-ref bv j)))
              (cond ((and (>= b 32) (<= b 63)) (loop (+ j 1)))
                    ((and (>= b 64) (<= b 126)) (+ j 1))
                    (else #f)
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%match-ansi-esc bv i len)
      (if
        (and (< (+ i 1) len)
          (= (bytevector-u8-ref bv i) 27)
          (let ((b (bytevector-u8-ref bv (+ i 1))))
            (or (and (>= b 48) (<= b 63))
              (and (>= b 32) (<= b 47) (< (+ i 2) len) (>= (bytevector-u8-ref bv (+ i 2)) 48))
              (and (>= b 64) (<= b 95) (not (memv b '(80 88 91 93 94 95))))
              (memv b '(99 102 103 104 105 106 107 108 109 110 113 114 115 116
                        117 121))
            ) ;or
          ) ;let
        ) ;and
        (let ((b (bytevector-u8-ref bv (+ i 1))))
          (if (and (>= b 32) (<= b 47)) (min len (+ i 3)) (+ i 2))
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%match-ansi-string bv i len)
      (if
        (and (< (+ i 1) len)
          (= (bytevector-u8-ref bv i) 27)
          (memv (bytevector-u8-ref bv (+ i 1)) '(80 88 94 95))
        ) ;and
        (let loop
          ((j (+ i 2)))
          (if (>= j len)
            #f
            (let ((b (bytevector-u8-ref bv j)))
              (cond ((= b 7) (+ j 1))
                    ((and (= b 27) (< (+ j 1) len) (= (bytevector-u8-ref bv (+ j 1)) 92)) (+ j 2))
                    ((= b 156) (+ j 1))
                    ((and (= b 194) (< (+ j 1) len) (= (bytevector-u8-ref bv (+ j 1)) 156)) (+ j 2))
                    (else (loop (+ j 1)))
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%match-ansi-c1-csi bv i len)
      (if
        (and (< (+ i 1) len)
          (= (bytevector-u8-ref bv i) 194)
          (= (bytevector-u8-ref bv (+ i 1)) 155)
        ) ;and
        (let loop
          ((j (+ i 2)) (prefix? #t))
          (if (>= j len)
            #f
            (let ((b (bytevector-u8-ref bv j)))
              (cond
               ((and prefix? (memv b '(40 41 91 93))) (loop (+ j 1) #t))
               ((and (>= b 48) (<= b 63)) (loop (+ j 1) #f))
               ((and (>= b 64) (<= b 126)) (+ j 1))
               (else #f)
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%match-ansi-osc bv i len)
      (if
        (and (< (+ i 1) len)
          (= (bytevector-u8-ref bv i) 27)
          (= (bytevector-u8-ref bv (+ i 1)) 93)
        ) ;and
        (let loop
          ((j (+ i 2)))
          (if (>= j len)
            #f
            (let ((b (bytevector-u8-ref bv j)))
              (cond ((= b 7) (+ j 1))
                    ((and (= b 27) (< (+ j 1) len) (= (bytevector-u8-ref bv (+ j 1)) 92)) (+ j 2))
                    ((= b 156) (+ j 1))
                    ((and (= b 194) (< (+ j 1) len) (= (bytevector-u8-ref bv (+ j 1)) 156)) (+ j 2))
                    (else (loop (+ j 1)))
              ) ;cond
            ) ;let
          ) ;if
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%match-ansi bv i len)
      (or (%match-ansi-csi bv i len)
        (%match-ansi-osc bv i len)
        (%match-ansi-string bv i len)
        (%match-ansi-c1-csi bv i len)
        (%match-ansi-esc bv i len)
      ) ;or
    ) ;define

    (define (%codepoint-width cp)
      (cond
       ((or (< cp 32) (and (>= cp 127) (< cp 160))) 0)
       ((or (= cp 173)
          (= cp 8203)
          (= cp 8204)
          (= cp 8205)
          (= cp 65279)
          (and (>= cp 768) (<= cp 879))
          (and (>= cp 7616) (<= cp 7679))
          (and (>= cp 8400) (<= cp 8447))
          (and (>= cp 65056) (<= cp 65071))
        ) ;or
        0
       ) ;
       ((or (and (>= cp 4352) (<= cp 4447))
          (and (>= cp 11904) (<= cp 42191))
          (and (>= cp 44032) (<= cp 55203))
          (and (>= cp 63744) (<= cp 64255))
          (and (>= cp 65040) (<= cp 65049))
          (and (>= cp 65072) (<= cp 65135))
          (and (>= cp 65280) (<= cp 65376))
          (and (>= cp 65504) (<= cp 65510))
          (and (>= cp 131072) (<= cp 196605))
          (and (>= cp 196608) (<= cp 262141))
          (and (>= cp 9728) (<= cp 10175))
          (and (>= cp 127744) (<= cp 129791))
        ) ;or
        2
       ) ;
       (else 1)
      ) ;cond
    ) ;define

    (define (%is-sgr-reset? s)
      (or (string=? s "\x1b;[0m") (string=? s "\x1b;[m"))
    ) ;define

    (define (%bv-contains-esc? bv len)
      (let loop
        ((i 0))
        (if (>= i len) #f (if (= (bytevector-u8-ref bv i) 27) #t (loop (+ i 1))))
      ) ;let
    ) ;define

    (define (%bv-next-esc bv start len)
      (let loop
        ((i start))
        (if (>= i len) #f (if (= (bytevector-u8-ref bv i) 27) i (loop (+ i 1))))
      ) ;let
    ) ;define

    (define (%bv-next-c1-csi bv start len)
      (let loop
        ((i start))
        (cond ((>= (+ i 1) len) #f)
              ((and (= (bytevector-u8-ref bv i) 194) (= (bytevector-u8-ref bv (+ i 1)) 155))
               i
              ) ;
              (else (loop (+ i 1)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%bv-next-ansi-start bv start len)
      (let ((esc (%bv-next-esc bv start len)) (c1 (%bv-next-c1-csi bv start len)))
        (if (and esc c1) (min esc c1) (or esc c1 len))
      ) ;let
    ) ;define

    (define (%strip-ansi-loop bv len i acc)
      (if (>= i len)
        (apply string-append (reverse acc))
        (let ((ansi-end (%match-ansi bv i len)))
          (if ansi-end
            (%strip-ansi-loop bv len ansi-end acc)
            (let* ((next (%bv-next-ansi-start bv (+ i 1) len)) (chunk (%clean-segment bv i next)))
              (%strip-ansi-loop bv len next (cons chunk acc))
            ) ;let*
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (%clean-segment bv start end)
      (utf8-replace-invalid (byte-vector->string (bytevector-copy bv start end)))
    ) ;define

    (define (strip-ansi str)
      (unless (string? str)
        (type-error "strip-ansi: str must be a string")
      ) ;unless
      (if (string=? str "")
        ""
        (let* ((bv (string->byte-vector str)) (len (bytevector-length bv)))
          (if (not (%bv-contains-esc? bv len))
            (utf8-replace-invalid str)
            (%strip-ansi-loop bv len 0 '())
          ) ;if
        ) ;let*
      ) ;if
    ) ;define

    (define (display-width str)
      (unless (string? str)
        (type-error "display-width: str must be a string")
      ) ;unless
      (if (string=? str "")
        0
        (let* ((bv (string->byte-vector str)) (len (bytevector-length bv)))
          (let loop
            ((i 0) (w 0))
            (if (>= i len)
              w
              (let ((ansi-end (%match-ansi bv i len)))
                (if ansi-end
                  (loop ansi-end w)
                  (let ((next (bytevector-advance-utf8-strict bv i len)))
                    (if (= next i)
                      (display-width (utf8-replace-invalid str))
                      (let* ((cp (utf8->codepoint-at bv i)) (cw (%codepoint-width cp)))
                        (loop next (+ w cw))
                      ) ;let*
                    ) ;if
                  ) ;let
                ) ;if
              ) ;let
            ) ;if
          ) ;let
        ) ;let*
      ) ;if
    ) ;define

    (define (display-width-prefix str n)
      (unless (string? str)
        (type-error "display-width-prefix: str must be a string")
      ) ;unless
      (unless (and (integer? n) (>= n 0))
        (type-error "display-width-prefix: n must be a non-negative integer")
      ) ;unless
      (if (or (= n 0) (string=? str ""))
        0
        (let* ((bv (string->byte-vector str)) (len (bytevector-length bv)))
          (let loop
            ((i 0) (count 0) (w 0))
            (if (or (>= count n) (>= i len))
              w
              (let ((ansi-end (%match-ansi bv i len)))
                (if ansi-end
                  (loop ansi-end count w)
                  (let ((next (bytevector-advance-utf8-strict bv i len)))
                    (if (= next i)
                      (display-width-prefix (utf8-replace-invalid str) n)
                      (let* ((cp (utf8->codepoint-at bv i)) (cw (%codepoint-width cp)))
                        (loop next (+ count 1) (+ w cw))
                      ) ;let*
                    ) ;if
                  ) ;let
                ) ;if
              ) ;let
            ) ;if
          ) ;let
        ) ;let*
      ) ;if
    ) ;define

  ) ;begin
) ;define-library
