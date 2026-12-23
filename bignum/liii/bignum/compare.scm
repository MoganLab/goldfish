;;; liii/bignum/compare.scm - bignum 比较与极值运算（由 liii/bignum.scm include）
;;;
;;; 将数值比较（= < > <= >=）与 max/min 集中于此。bn:num-eq-2 / bn:num-lt-2
;;; 为二元比较核心：当一侧为 bigint/bigrat 或绝对值 ≥ 2^53 的原生精确整数、
;;; 另一侧为 inexact 实数时，先把 inexact 侧精确化再递归比较，避免 C 层把
;;; 大整数隐式转 double 造成的精度丢失。
;;;
;;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;  http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

(define (bn:num-eq-2 a b)
  (cond
   ((and (bn:exact-int? a) (bn:exact-int? b))
    (if (or (bigint? a) (bigint? b))
      (bigint=? (bn:to-bigint a) (bn:to-bigint b))
      (native:= a b)
    ) ;if
   ) ;
   ((and (bn:complex-any? a) (bn:number? b)) (bn:complex-eq? a b))
   ((and (bn:complex-any? b) (bn:number? a)) (bn:complex-eq? a b))
   ((and (bn:exact-rat-any? a) (bn:exact-rat-any? b))
    (bigint=? (bigint-multiply (bn:exact-rat-num a) (bn:exact-rat-den b))
      (bigint-multiply (bn:exact-rat-num b) (bn:exact-rat-den a))
    ) ;bigint=?
   ) ;
   ((and (or (bigint? a) (bigrat? a)) (native:real? b))
    (if (bn:finite-real? b)
      (if (not (native:< (native:abs b) 9007199254740992.0))
        (bn:num-eq-2 a (bn:inexact-large->bigint b))
        (and (bigrat? a) (bn:num-eq-2 a (native:exact b)))
      ) ;if
      #f
    ) ;if
   ) ;
   ((and (or (bigint? b) (bigrat? b)) (native:real? a)) (bn:num-eq-2 b a))
   ((and (bn:exact-int? b)
      (not (bigint? b))
      (native:real? a)
      (bn:finite-real? a)
      (not (native:< (native:abs b) 9007199254740992.0))
    ) ;and
    (bn:num-eq-2 (bn:exact a) b)
   ) ;
   ((and (bn:exact-int? a)
      (not (bigint? a))
      (native:real? b)
      (bn:finite-real? b)
      (not (native:< (native:abs a) 9007199254740992.0))
    ) ;and
    (bn:num-eq-2 a (bn:exact b))
   ) ;
   (else (native:= (bn:to-inexact a) (bn:to-inexact b)))
  ) ;cond
) ;define

(define (bn:num-lt-2 a b)
  (cond
   ((and (bn:exact-int? a) (bn:exact-int? b))
    (if (or (bigint? a) (bigint? b))
      (bigint<? (bn:to-bigint a) (bn:to-bigint b))
      (native:< a b)
    ) ;if
   ) ;
   ((and (bn:exact-rat-any? a) (bn:exact-rat-any? b))
    (bigint<? (bigint-multiply (bn:exact-rat-num a) (bn:exact-rat-den b))
      (bigint-multiply (bn:exact-rat-num b) (bn:exact-rat-den a))
    ) ;bigint<?
   ) ;
   ((and (or (bigint? a) (bigrat? a)) (native:real? b))
    (if (bn:finite-real? b)
      (if (not (native:< (native:abs b) 9007199254740992.0))
        (bn:num-lt-2 a (bn:inexact-large->bigint b))
        (if (bigint? a) (bigint-negative? a) (bn:num-lt-2 a (native:exact b)))
      ) ;if
      (native:= b +inf.0)
    ) ;if
   ) ;
   ((and (or (bigint? b) (bigrat? b)) (native:real? a))
    (if (bn:finite-real? a)
      (if (not (native:< (native:abs a) 9007199254740992.0))
        (bn:num-lt-2 (bn:inexact-large->bigint a) b)
        (if (bigint? b) (bigint-positive? b) (bn:num-lt-2 (native:exact a) b))
      ) ;if
      (native:= a -inf.0)
    ) ;if
   ) ;
   ((and (bn:exact-int? b)
      (not (bigint? b))
      (native:real? a)
      (bn:finite-real? a)
      (not (native:< (native:abs b) 9007199254740992.0))
    ) ;and
    (bn:num-lt-2 (bn:exact a) b)
   ) ;
   ((and (bn:exact-int? a)
      (not (bigint? a))
      (native:real? b)
      (bn:finite-real? b)
      (not (native:< (native:abs a) 9007199254740992.0))
    ) ;and
    (bn:num-lt-2 a (bn:exact b))
   ) ;
   (else (native:< (bn:to-inexact a) (bn:to-inexact b)))
  ) ;cond
) ;define

(define (bn:make-cmp-op cmp2 real-only?)
  (lambda (a . rest)
    (if (null? rest)
      (begin
        (if real-only?
          (unless (bn:real? a)
            (native:< a 0)
          ) ;unless
          (unless (bn:number? a)
            (native:= a 0)
          ) ;unless
        ) ;if
        #t
      ) ;begin
      (let loop
        ((x a) (y (car rest)) (r (cdr rest)))
        (if (cmp2 x y) (if (null? r) #t (loop y (car r) (cdr r))) #f)
      ) ;let
    ) ;if
  ) ;lambda
) ;define

(define bn:= (bn:make-cmp-op bn:num-eq-2 #f))

(define bn:< (bn:make-cmp-op bn:num-lt-2 #t))

(define bn:> (bn:make-cmp-op (lambda (a b) (bn:num-lt-2 b a)) #t))

(define bn:<=
  (bn:make-cmp-op (lambda (a b) (or (bn:num-lt-2 a b) (bn:num-eq-2 a b))) #t)
) ;define

(define bn:>=
  (bn:make-cmp-op (lambda (a b) (or (bn:num-lt-2 b a) (bn:num-eq-2 a b))) #t)
) ;define

(define (bn:max first . rest)
  (let loop
    ((best first) (xs rest) (has-inexact (bn:inexact? first)))
    (if (null? xs)
      (if (and has-inexact (bn:exact? best)) (bn:inexact best) best)
      (let* ((x (car xs)) (inx (or has-inexact (bn:inexact? x))))
        (loop (if (bn:num-lt-2 best x) x best) (cdr xs) inx)
      ) ;let*
    ) ;if
  ) ;let
) ;define

(define (bn:min first . rest)
  (let loop
    ((best first) (xs rest) (has-inexact (bn:inexact? first)))
    (if (null? xs)
      (if (and has-inexact (bn:exact? best)) (bn:inexact best) best)
      (let* ((x (car xs)) (inx (or has-inexact (bn:inexact? x))))
        (loop (if (bn:num-lt-2 x best) x best) (cdr xs) inx)
      ) ;let*
    ) ;if
  ) ;let
) ;define
