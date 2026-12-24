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

(define-syntax match-syntax-error
  (syntax-rules ()
    ((_) (match-syntax-error "invalid match-syntax-error usage"))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match
  (syntax-rules ()
    ((match) (match-syntax-error "missing match expression"))
    ((match atom) (match-syntax-error "no match clauses"))
    ((match (app ...) (pat . body) ...)
     (let ((v (app ...)))
       (match-next v ((app ...) (set! (app ...))) (pat . body) ...)
     ) ;let
    ) ;
    ((match #(vec ...) (pat . body) ...)
     (let ((v #(vec ...)))
       (match-next v (v (set! v)) (pat . body) ...)
     ) ;let
    ) ;
    ((match atom (pat . body) ...)
     (let ((v atom))
       (match-next v (atom (set! atom)) (pat . body) ...)
     ) ;let
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-next
  (syntax-rules (=>)
    ;; no more clauses, the match failed
    ((match-next v g+s)
     ;; Here we call error in non-tail context, so that the backtrace
     ;; can show the source location of the failing match form.
     (begin
       (error 'match-error "no matching pattern" v)
       #f
     ) ;begin
    ) ;
    ;; named failure continuation
    ((match-next v g+s (pat (=> failure) . body) . rest)
     (let ((failure (lambda () (match-next v g+s . rest))))
       ;; match-one analyzes the pattern for us
       (match-one v pat g+s (match-drop-ids (begin . body)) (failure) ())
     ) ;let
    ) ;
    ;; anonymous failure continuation, give it a dummy name
    ((match-next v g+s (pat . body) . rest)
     (match-next v g+s (pat (=> failure) . body) . rest)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-one
  (syntax-rules ()
    ;; If it's a list of two or more values, check to see if the
    ;; second one is an ellipsis and handle accordingly, otherwise go
    ;; to MATCH-TWO.
    ((match-one v (p q . r) g+s sk fk i)
     (match-check-ellipsis q
       (match-extract-vars p (match-gen-ellipsis v p r g+s sk fk i) i ())
       (match-two v (p q . r) g+s sk fk i)
     ) ;match-check-ellipsis
    ) ;
    ;; Go directly to MATCH-TWO.
    ((match-one . x) (match-two . x))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-two
  (syntax-rules (_ ___ ..1 *** quote quasiquote ? $ = and or not set! get!)
    ((match-two v () g+s (sk ...) fk i) (if (null? v) (sk ... i) fk))
    ((match-two v 'p g+s (sk ...) fk i) (if (equal? v 'p) (sk ... i) fk))
    ((match-two v (quasiquote p) . x) (match-quasiquote v p . x))
    ((match-two v (#_apply-values p) g+s sk fk i)
     (match-apply-values v p g+s sk fk i))
    ((match-two v (#_list-values . p) g+s sk fk i)
     (match-list-values v p g+s sk fk i))
    ((match-two v (#_<list*> head tail) g+s sk fk i)
     (match-list-star v head tail g+s sk fk i))
    ((match-two v (and) g+s (sk ...) fk i) (sk ... i))
    ((match-two v (and p q ...) g+s sk fk i)
     (match-one v p g+s (match-one v (and q ...) g+s sk fk) fk i)
    ) ;
    ((match-two v (or) g+s sk fk i) fk)
    ((match-two v (or p) . x) (match-one v p . x))
    ((match-two v (or p ...) g+s sk fk i)
     (match-extract-vars (or p ...) (match-gen-or v (p ...) g+s sk fk i) i ())
    ) ;
    ((match-two v (not p) g+s (sk ...) fk i)
     (match-one v p g+s (match-drop-ids fk) (sk ... i) i)
    ) ;
    ((match-two v (get! getter) (g s) (sk ...) fk i)
     (let ((getter (lambda () g)))
       (sk ... i)
     ) ;let
    ) ;
    ((match-two v (set! setter) (g (s ...)) (sk ...) fk i)
     (let ((setter (lambda (x) (s ... x))))
       (sk ... i)
     ) ;let
    ) ;
    ((match-two v (? pred . p) g+s sk fk i)
     (if (pred v) (match-one v (and . p) g+s sk fk i) fk)
    ) ;
    ((match-two v (= proc p) . x) (let ((w (proc v))) (match-one w p . x)))
    ((match-two v (p ___ . r) g+s sk fk i)
     (match-extract-vars p (match-gen-ellipsis v p r g+s sk fk i) i ())
    ) ;
    ((match-two v (p ..1 . r) g+s sk fk i)
     (match-extract-vars p (match-gen-ellipsis-1 v p r g+s sk fk i) i ())
    ) ;
    ((match-two v (p) g+s sk fk i)
     (if (and (pair? v) (null? (cdr v)))
       (let ((w (car v)))
         (match-one w p ((car v) (set-car! v)) sk fk i)
       ) ;let
       fk
     ) ;if
    ) ;
    ((match-two v (p *** q) g+s sk fk i)
     (match-extract-vars p (match-gen-search v p q g+s sk fk i) i ())
    ) ;
    ((match-two v (p *** . q) g+s sk fk i)
     (match-syntax-error "invalid use of ***" (p *** . q))
    ) ;
    ((match-two v ($ rec p ...) g+s sk fk i)
     (if (is-a? v rec) (match-record-refs v rec 0 (p ...) g+s sk fk i) fk)
    ) ;
    ((match-two v (p . q) g+s sk fk i)
     (if (pair? v)
       (let ((w (car v)) (x (cdr v)))
         (match-one w
           p
           ((car v) (set-car! v))
           (match-one x q ((cdr v) (set-cdr! v)) sk fk)
           fk
           i
         ) ;match-one
       ) ;let
       fk
     ) ;if
    ) ;
    ((match-two v #(p ...) g+s . x) (match-vector v 0 () (p ...) . x))
    ((match-two v _ g+s (sk ...) fk i) (sk ... i))
    ;; Not a pair or vector or special literal, test to see if it's a
    ;; new symbol, in which case we just bind it, or if it's an
    ;; already bound symbol or some other literal, in which case we
    ;; compare it with EQUAL?.
    ((match-two v x g+s (sk ...) fk (id ...))
     (let-syntax
       ((new-sym? (syntax-rules (id ...)
                    ((new-sym? x sk2 fk2) sk2)
                    ((new-sym? y sk2 fk2) fk2)
                  ) ;syntax-rules
        ) ;new-sym?
       ) ;
       (new-sym? random-sym-to-match
         (let ((x v))
           (sk ... (id ... x))
         ) ;let
         (if (equal? v x) (sk ... (id ...)) fk)
       ) ;new-sym?
     ) ;let-syntax
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-apply-values
  (syntax-rules ()
    ((_ v p g+s sk fk i)
     (if (list? v)
       (match-one v p g+s sk fk i)
       fk
     ) ;if
    ) ;
  ))

(define-syntax match-list-values
  (syntax-rules ()
    ((_ v () g+s (sk ...) fk i)
     (if (null? v) (sk ... i) fk))
    ((_ v ((#_apply-values p)) g+s sk fk i)
     (match-apply-values v p g+s sk fk i))
    ((_ v ((#_apply-values p) . rest) g+s sk fk i)
     (let ((rlen (length 'rest)))
       (if (list? v)
         (let ((vlen (length v)))
           (if (>= vlen rlen)
             (let loop ((cur v) (n (- vlen rlen)) (acc '()))
               (if (<= n 0)
                 (match-one (reverse acc) p g+s
                   (match-list-values cur rest g+s sk fk)
                   fk
                   i)
                 (loop (cdr cur) (- n 1) (cons (car cur) acc))))
             fk))
         fk)))
    ((_ v (p . rest) g+s sk fk i)
     (if (pair? v)
       (let ((w (car v)) (x (cdr v)))
         (match-one w p ((car v) (set-car! v))
           (match-list-values x rest g+s sk fk)
           fk
           i))
       fk))
  ))

(define-syntax match-list-star
  (syntax-rules ()
    ((_ v (#_list-values p) tail g+s sk fk i)
     (if (pair? v)
       (let ((w (car v)) (x (cdr v)))
         (match-one w p ((car v) (set-car! v))
           (match-list-star-tail-step v x tail g+s sk fk)
           fk
           i))
       fk))
    ((_ v (#_list-values p1 p2 . prest) tail g+s sk fk i)
     (if (pair? v)
       (let ((w (car v)) (x (cdr v)))
         (match-one w p1 ((car v) (set-car! v))
           (match-list-star x (#_list-values p2 . prest) tail g+s sk fk)
           fk
           i))
       fk))
  ))

(define-syntax match-list-star-tail-step
  (syntax-rules ()
    ((_ v x (#_apply-values t) g+s sk fk i)
     (match-apply-values x t g+s sk fk i))
    ((_ v x tail g+s sk fk i)
     (match-one x tail ((cdr v) (set-cdr! v)) sk fk i))
  ))

(define-syntax match-quasiquote
  (syntax-rules (unquote unquote-splicing quasiquote)
    ((_ v (unquote p) g+s sk fk i) (match-one v p g+s sk fk i))
    ((_ v ((unquote-splicing p)) g+s sk fk i)
     (match-apply-values v p g+s sk fk i)
    ) ;
    ((_ v ((unquote-splicing p) . rest) g+s sk fk i)
     (if (pair? v)
       (match-one v (p . tmp) (match-quasiquote tmp rest g+s sk fk) fk i)
       fk
     ) ;if
    ) ;
    ((_ v (quasiquote p) g+s sk fk i . depth) (match-quasiquote v p g+s sk fk i #f . depth))
    ((_ v (unquote p) g+s sk fk i x . depth) (match-quasiquote v p g+s sk fk i . depth))
    ((_ v (unquote-splicing p) g+s sk fk i x . depth) (match-quasiquote v p g+s sk fk i . depth))
    ((_ v (p . q) g+s sk fk i . depth)
     (if (pair? v)
       (let ((w (car v)) (x (cdr v)))
         (match-quasiquote
           w
           p
           g+s
           (match-quasiquote-step x q g+s sk fk depth)
           fk
           i
           .
           depth
         ) ;
       ) ;let
       fk
     ) ;if
    ) ;
    ((_ v #(elt ...) g+s sk fk i . depth)
     (if (vector? v)
       (let ((ls (vector->list v)))
         (match-quasiquote ls (elt ...) g+s sk fk i . depth)
       ) ;let
       fk
     ) ;if
    ) ;
    ((_ v x g+s sk fk i . depth) (match-one v 'x g+s sk fk i))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-quasiquote-step
  (syntax-rules ()
    ((match-quasiquote-step x q g+s sk fk depth i)
     (match-quasiquote x q g+s sk fk i . depth)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-drop-ids
  (syntax-rules ()
    ((_ expr ids ...) expr)
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-tuck-ids
  (syntax-rules ()
    ((_ (letish args (expr ...)) ids ...) (letish args (expr ... ids ...)))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-drop-first-arg
  (syntax-rules ()
    ((_ arg expr) expr)
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-or
  (syntax-rules ()
    ((_ v p g+s (sk ...) fk (i ...) ((id id-ls) ...))
     (let ((sk2 (lambda (id ...) (sk ... (i ... id ...)))))
       (match-gen-or-step v p g+s (match-drop-ids (sk2 id ...)) fk (i ...))
     ) ;let
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-or-step
  (syntax-rules ()
    ((_ v () g+s sk fk . x)
     ;; no OR clauses, call the failure continuation
     fk
    ) ;
    ((_ v (p) . x)
     ;; last (or only) OR clause, just expand normally
     (match-one v p . x)
    ) ;
    ((_ v (p . q) g+s sk fk i)
     ;; match one and try the remaining on failure
     (let ((fk2 (lambda () (match-gen-or-step v q g+s sk fk i))))
       (match-one v p g+s sk (fk2) i)
     ) ;let
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-ellipsis-1
  (syntax-rules ()
    ;; ..1 要求非空列表：为空直接失败，非空退化为 (p ...)
    ((_ v p () g+s sk fk i ids)
     (if (pair? v)
       (match-gen-ellipsis v p () g+s sk fk i ids)
       fk
     ) ;if
    ) ;
    ;; ..1 带尾部模式：与 match-gen-ellipsis 的通配分支相同，
    ;; 但要求列表长度至少为 tail-len+1（p 至少匹配一次）
    ((_ v p r g+s sk fk (i ...) ((id id-ls) ...))
     (match-verify-no-ellipsis r
       (match-bound-identifier-memv p
         (i ...)
         (let loop
           ((ls v) (expect p))
           (cond ((null? expect)
                  (if (null? p)
                    fk
                    (match-one ls r (#f #f) sk fk (i ...))
                  ) ;if
                 ) ;
                 ((pair? ls)
                  (let ((w (car ls)) (e (car expect)))
                    (if (equal? (car ls) (car expect))
                      (match-drop-ids (loop (cdr ls) (cdr expect)))
                      fk
                    ) ;if
                  ) ;let
                 ) ;
                 (else fk)
           ) ;cond
         ) ;let
         (let* ((tail-len (length 'r)) (ls v) (len (and (proper-list? ls) (length ls))))
           (if (or (not len) (< len (+ tail-len 1)))
             fk
             (let loop
               ((ls ls) (n len) (id-ls '()) ...)
               (cond
                ((= n tail-len)
                 (let ((id (reverse id-ls)) ...)
                   (match-one ls r (#f #f) sk fk (i ... id ...))
                 ) ;let
                ) ;
                ((pair? ls)
                 (let ((w (car ls)))
                   (match-one w
                     p
                     ((car ls) (set-car! ls))
                     (match-drop-ids (loop (cdr ls) (- n 1) (cons id id-ls) ...))
                     fk
                     (i ...)
                   ) ;match-one
                 ) ;let
                ) ;
                (else fk)
               ) ;cond
             ) ;let
           ) ;if
         ) ;let*
       ) ;match-bound-identifier-memv
     ) ;match-verify-no-ellipsis
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-ellipsis
  (syntax-rules ()
    ((_ v p () g+s (sk ...) fk i ((id id-ls) ...))
     (match-check-identifier p
       ;; simplest case equivalent to (p ...), just bind the list
       (let ((w v))
         (if (proper-list? w) (match-one w p g+s (sk ...) fk i) fk)
       ) ;let
       ;; simple case, match all elements of the list
       (let loop
         ((ls v) (id-ls '()) ...)
         (cond
          ((null? ls) (let ((id (reverse id-ls)) ...) (sk ... i)))
          ((pair? ls)
           (let ((w (car ls)))
             (match-one w
               p
               ((car ls) (set-car! ls))
               (match-drop-ids (loop (cdr ls) (cons id id-ls) ...))
               fk
               i
             ) ;match-one
           ) ;let
          ) ;
          (else fk)
         ) ;cond
       ) ;let
     ) ;match-check-identifier
    ) ;
    ((_ v p r g+s sk fk (i ...) ((id id-ls) ...))
     (match-verify-no-ellipsis r
       (match-bound-identifier-memv p
         (i ...)
         ;; p is bound, match the list up to the known length, then
         ;; match the trailing patterns
         (let loop
           ((ls v) (expect p))
           (cond ((null? expect) (match-one ls r (#f #f) sk fk (i ...))
                 ) ;
                 ((pair? ls)
                  (let ((w (car ls)) (e (car expect)))
                    (if (equal? (car ls) (car expect))
                      (match-drop-ids (loop (cdr ls) (cdr expect)))
                      fk
                    ) ;if
                  ) ;let
                 ) ;
                 (else fk)
           ) ;cond
         ) ;let
         ;; general case, trailing patterns to match, keep track of the
         ;; remaining list length so we don't need any backtracking
         (let* ((tail-len (length 'r)) (ls v) (len (and (proper-list? ls) (length ls))))
           (if (or (not len) (< len tail-len))
             fk
             (let loop
               ((ls ls) (n len) (id-ls '()) ...)
               (cond
                ((= n tail-len)
                 (let ((id (reverse id-ls)) ...)
                   (match-one ls r (#f #f) sk fk (i ... id ...))
                 ) ;let
                ) ;
                ((pair? ls)
                 (let ((w (car ls)))
                   (match-one w
                     p
                     ((car ls) (set-car! ls))
                     (match-drop-ids (loop (cdr ls) (- n 1) (cons id id-ls) ...))
                     fk
                     (i ...)
                   ) ;match-one
                 ) ;let
                ) ;
                (else fk)
               ) ;cond
             ) ;let
           ) ;if
         ) ;let*
       ) ;match-bound-identifier-memv
     ) ;match-verify-no-ellipsis
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-verify-no-ellipsis
  (syntax-rules (___ ..1)
    ((_ (___ . y) sk)
     (match-syntax-error "multiple ellipsis patterns not allowed at same level")
    ) ;
    ((_ (..1 . y) sk)
     (match-syntax-error "multiple ellipsis patterns not allowed at same level")
    ) ;
    ((_ (x . y) sk)
     (match-check-ellipsis x
       (match-syntax-error "multiple ellipsis patterns not allowed at same level")
       (match-verify-no-ellipsis y sk)
     ) ;match-check-ellipsis
    ) ;
    ((_ () sk) sk)
    ((_ x sk) (match-syntax-error "dotted tail not allowed after ellipsis" x))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-search
  (syntax-rules ()
    ((match-gen-search v p q g+s sk fk i ((id id-ls) ...))
     (letrec ((try
                (lambda (w fail id-ls ...)
                  (match-one w
                    q
                    g+s
                    (match-tuck-ids
                      (let ((id (reverse id-ls)) ...)
                        sk
                      ) ;let
                    ) ;match-tuck-ids
                    (next w fail id-ls ...)
                    i
                  ) ;match-one
                ) ;lambda
              ) ;try
              (next
                (lambda (w fail id-ls ...)
                  (if (not (pair? w))
                    (fail)
                    (let ((u (car w)))
                      (match-one u
                        p
                        ((car w) (set-car! w))
                        (match-drop-ids
                          ;; accumulate the head variables from
                          ;; the p pattern, and loop over the tail
                          (let ((id-ls (cons id id-ls)) ...)
                            (let lp
                              ((ls (cdr w)))
                              (if (pair? ls) (try (car ls) (lambda () (lp (cdr ls))) id-ls ...) (fail))
                            ) ;let
                          ) ;let
                        ) ;match-drop-ids
                        (fail)
                        i
                      ) ;match-one
                    ) ;let
                  ) ;if
                ) ;lambda
              ) ;next
             ) ;
       ;; the initial id-ls binding here is a dummy to get the right
       ;; number of '()s
       (let ((id-ls '()) ...)
         (try v (lambda () fk) id-ls ...)
       ) ;let
     ) ;letrec
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-vector
  (syntax-rules (___ ..1)
    ((_ v n pats (p ___) sk fk i) (match-gen-vector-ellipsis 0 v n pats p sk fk i))
    ((_ v n pats (p ..1) sk fk i) (match-gen-vector-ellipsis 1 v n pats p sk fk i))
    ((_ v n pats (p q) . x)
     (match-check-ellipsis q
      (match-gen-vector-ellipsis 0 v n pats p . x)
      (match-vector-two v n pats (p q) . x)
     ) ;match-check-ellipsis
    ) ;
    ((_ . x) (match-vector-two . x))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-vector-two
  (syntax-rules ()
    ((_ v n ((pat index) ...) () sk fk i)
     (if (vector? v)
       (let ((len (vector-length v)))
         (if (= len n) (match-vector-step v ((pat index) ...) sk fk i) fk)
       ) ;let
       fk
     ) ;if
    ) ;
    ((_ v n (pats ...) (p . q) . x) (match-vector v (+ n 1) (pats ... (p n)) q . x))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-vector-step
  (syntax-rules ()
    ((_ v () (sk ...) fk i) (sk ... i))
    ((_ v ((pat index) . rest) sk fk i)
     (let ((w (vector-ref v index)))
       (match-one w
         pat
         ((vector-ref v index) (vector-set! v index))
         (match-vector-step v rest sk fk)
         fk
         i
       ) ;match-one
     ) ;let
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-gen-vector-ellipsis
  (syntax-rules ()
    ((_ min-len v n ((pat index) ...) p sk fk i)
     (if (vector? v)
       (let ((len (vector-length v)))
         (if (>= len (+ n min-len))
           (match-vector-step v ((pat index) ...) (match-vector-tail v p n len sk fk) fk i)
           fk
         ) ;if
       ) ;let
       fk
     ) ;if
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-vector-tail
  (syntax-rules ()
    ((_ v p n len sk fk i)
     (match-extract-vars p (match-vector-tail-two v p n len sk fk i) i ())
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-vector-tail-two
  (syntax-rules ()
    ((_ v p n len (sk ...) fk i ((id id-ls) ...))
     (let loop
       ((j n) (id-ls '()) ...)
       (if (>= j len)
         (let ((id (reverse id-ls)) ...)
           (sk ... i)
         ) ;let
         (let ((w (vector-ref v j)))
           (match-one w
             p
             ((vector-ref v j) (vector-set! v j))
             (match-drop-ids (loop (+ j 1) (cons id id-ls) ...))
             fk
             i
           ) ;match-one
         ) ;let
       ) ;if
     ) ;let
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-record-refs
  (syntax-rules ()
    ((_ v rec n (p . q) g+s sk fk i)
     (let ((w (slot-ref rec v n)))
       (match-one w
         p
         ((slot-ref rec v n) (slot-set! rec v n))
         (match-record-refs v rec (+ n 1) q g+s sk fk)
         fk
         i
       ) ;match-one
     ) ;let
    ) ;
    ((_ v rec n () g+s (sk ...) fk i) (sk ... i))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-extract-vars
  (syntax-rules (_ ___ ..1 *** ? $ = quote quasiquote and or not get! set!)
    ((match-extract-vars (? pred . p) . x) (match-extract-vars p . x))
    ((match-extract-vars ($ rec . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (= proc p) . x) (match-extract-vars p . x))
    ((match-extract-vars 'x (k ...) i v) (k ... v))
    ((match-extract-vars (quasiquote x) k i v) (match-extract-quasiquote-vars x k i v (#t)))
    ((match-extract-vars (#_apply-values p) . x) (match-extract-vars p . x))
    ((match-extract-vars (#_list-values . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (#_<list*> . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (and . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (or . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (not . p) . x) (match-extract-vars p . x))
    ((match-extract-vars (p ___ . r) k i v)
     (match-extract-vars (p . r) k i v)
    ) ;
    ((match-extract-vars (p ..1 . r) k i v)
     (match-extract-vars (p . r) k i v)
    ) ;
    ;; A non-keyword pair, expand the CAR with a continuation to
    ;; expand the CDR.
    ((match-extract-vars (p q . r) k i v)
     (match-check-ellipsis q
       (match-extract-vars (p . r) k i v)
       (match-extract-vars p (match-extract-vars-step (q . r) k i v) i ())
     ) ;match-check-ellipsis
    ) ;
    ((match-extract-vars (p . q) k i v)
     (match-extract-vars p (match-extract-vars-step q k i v) i ())
    ) ;
    ((match-extract-vars #(p ...) . x) (match-extract-vars (p ...) . x))
    ((match-extract-vars _ (k ...) i v) (k ... v))
    ((match-extract-vars ___ (k ...) i v) (k ... v))
    ((match-extract-vars *** (k ...) i v) (k ... v))
    ((match-extract-vars ..1 (k ...) i v) (k ... v))
    ;; This is the main part, the only place where we might add a new
    ;; var if it's an unbound symbol.
    ((match-extract-vars p (k ...) (i ...) v)
     (let-syntax
       ((new-sym? (syntax-rules (i ...)
                    ((new-sym? p sk fk) sk)
                    ((new-sym? any sk fk) fk)
                  ) ;syntax-rules
        ) ;new-sym?
       ) ;
       (new-sym? random-sym-to-match (k ... ((p p-ls) . v)) (k ... v))
     ) ;let-syntax
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-extract-vars-step
  (syntax-rules ()
    ((_ p k i v ((v2 v2-ls) ...))
     (match-extract-vars p k (v2 ... . i) ((v2 v2-ls) ... . v))
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-extract-quasiquote-vars
  (syntax-rules (quasiquote unquote unquote-splicing)
    ((match-extract-quasiquote-vars (quasiquote x) k i v d)
     (match-extract-quasiquote-vars x k i v (#t . d))
    ) ;
    ((match-extract-quasiquote-vars (unquote-splicing x) k i v d)
     (match-extract-quasiquote-vars (unquote x) k i v d)
    ) ;
    ((match-extract-quasiquote-vars (unquote x) k i v (#t)) (match-extract-vars x k i v))
    ((match-extract-quasiquote-vars (unquote x) k i v (#t . d))
     (match-extract-quasiquote-vars x k i v d)
    ) ;
    ((match-extract-quasiquote-vars (x . y) k i v d)
     (match-extract-quasiquote-vars x
       (match-extract-quasiquote-vars-step y k i v d)
       i
       ()
       d
     ) ;match-extract-quasiquote-vars
    ) ;
    ((match-extract-quasiquote-vars #(x ...) k i v d)
     (match-extract-quasiquote-vars (x ...) k i v d)
    ) ;
    ((match-extract-quasiquote-vars x (k ...) i v d) (k ... v))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-extract-quasiquote-vars-step
  (syntax-rules ()
    ((_ x k i v d ((v2 v2-ls) ...))
     (match-extract-quasiquote-vars x k (v2 ... . i) ((v2 v2-ls) ... . v) d)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-lambda
  (syntax-rules ()
    ((_ (pattern . body) ...) (lambda (expr) (match expr (pattern . body) ...)))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-lambda*
  (syntax-rules ()
    ((_ (pattern . body) ...) (lambda expr (match expr (pattern . body) ...)))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-let
  (syntax-rules ()
    ((_ ((var value) ...) . body)
     (match-let/helper let () () ((var value) ...) . body)
    ) ;
    ((_ loop ((var init) ...) . body)
     (match-named-let loop () ((var init) ...) . body)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-letrec
  (syntax-rules ()
    ((_ ((var value) ...) . body)
     (match-let/helper letrec () () ((var value) ...) . body)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-let/helper
  (syntax-rules ()
    ((_ binder ((var expr) ...) () () . body) (binder ((var expr) ...) . body))
    ((_ binder ((var expr) ...) ((pat tmp) ...) () . body)
     (binder ((var expr) ...) (match-let* ((pat tmp) ...) . body))
    ) ;
    ((_ binder (v ...) (p ...) (((a . b) expr) . rest) . body)
     (match-let/helper binder (v ... (tmp expr)) (p ... ((a . b) tmp)) rest . body)
    ) ;
    ((_ binder (v ...) (p ...) ((#(a ...) expr) . rest) . body)
     (match-let/helper binder (v ... (tmp expr)) (p ... (#(a ...) tmp)) rest . body)
    ) ;
    ((_ binder (v ...) (p ...) ((a expr) . rest) . body)
     (match-let/helper binder (v ... (a expr)) (p ...) rest . body)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-named-let
  (syntax-rules ()
    ((_ loop ((pat expr var) ...) () . body)
     (let loop
       ((var expr) ...)
       (match-let ((pat var) ...) . body)
     ) ;let
    ) ;
    ((_ loop (v ...) ((pat expr) . rest) . body)
     (match-named-let loop (v ... (pat expr tmp)) rest . body)
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-let*
  (syntax-rules ()
    ((_ () . body) (let () . body))
    ((_ ((pat expr) . rest) . body) (match expr (pat (match-let* rest . body))))
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-check-ellipsis
  (syntax-rules (...)
    ((match-check-ellipsis ... success-k failure-k) success-k)
    ((match-check-ellipsis (a . b) success-k failure-k) failure-k)
    ((match-check-ellipsis #(a ...) success-k failure-k) failure-k)
    ((match-check-ellipsis other success-k failure-k) failure-k)
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-check-identifier
  (syntax-rules ()
    ;; fast-case failures, lists and vectors are not identifiers
    ((_ (x . y) success-k failure-k) failure-k)
    ((_ #(x ...) success-k failure-k) failure-k)
    ;; x is an atom
    ((_ x success-k failure-k)
     (let-syntax
       ((sym? (syntax-rules ()
                ;; if the symbol `abracadabra' matches x, then x is a
                ;; symbol
                ((sym? x sk fk) sk)
                ;; otherwise x is a non-symbol datum
                ((sym? y sk fk) fk)
              ) ;syntax-rules
        ) ;sym?
       ) ;
       (sym? abracadabra success-k failure-k)
     ) ;let-syntax
    ) ;
  ) ;syntax-rules
) ;define-syntax

(define-syntax match-bound-identifier-memv
  (syntax-rules ()
    ((match-bound-identifier-memv a (id ...) sk fk)
     (match-check-identifier a
       (let-syntax
         ((memv? (syntax-rules (id ...)
                   ((memv? a sk2 fk2) fk2)
                   ((memv? anything-else sk2 fk2) sk2)
                 ) ;syntax-rules
          ) ;memv?
         ) ;
         (memv? random-sym-to-match sk fk)
       ) ;let-syntax
       fk
     ) ;match-check-identifier
    ) ;
  ) ;syntax-rules
) ;define-syntax
