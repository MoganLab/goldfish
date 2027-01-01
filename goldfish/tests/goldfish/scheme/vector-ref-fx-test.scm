;; vector-ref 的 fx 快路径（fx_vref_ss/st/ts/tu/ot/gt）在多维向量上的语义回归测试。
;; rank > 1 的向量用单索引 vector-ref 必须返回子向量，且索引必须小于第一维长度，
;; 不能退化为按一维平坦索引返回标量元素。

(import (liii check) (scheme base))

(check-set-mode! 'report-failed)

(define fx-vref-global-vec (make-vector (list 3 2) 7))

(define fx-vref-m fx-vref-global-vec)

(define fx-vref-i 0)

(define fx-vref-z2 0)

;; fx_vref_ss：向量与索引均通过 lookup 解析

(define fx-vref-ss-f
  (lambda (z1 z2) (if z1 (vector-ref fx-vref-m fx-vref-i) #f))
) ;define

(define (fx-vref-ss-call z1 z2)
  (fx-vref-ss-f z1 z2)
) ;define

;; fx_vref_st：arg2 == var1（参数索引），arg1 为另一参数向量名

(define (fx-vref-st-f i m)
  (vector-ref m i)
) ;define

(define (fx-vref-st-call i m)
  (fx-vref-st-f i m)
) ;define

;; fx_vref_ts：arg1 == var1（参数向量），arg2 为外部符号索引

(define (fx-vref-ts-f m z2)
  (vector-ref m fx-vref-i)
) ;define

(define (fx-vref-ts-call m z2)
  (fx-vref-ts-f m z2)
) ;define

;; fx_vref_tu：arg1 == var1 且 arg2 == var2（向量与索引均为参数）

(define (fx-vref-tu-f m i)
  (vector-ref m i)
) ;define

(define (fx-vref-tu-call m i)
  (fx-vref-tu-f m i)
) ;define

;; fx_vref_ot：向量是外层闭包捕获的非全局变量，索引是参数

(define fx-vref-ot-f
 ((lambda (v) (lambda (i z2) (vector-ref v i))) fx-vref-global-vec)
) ;define

(define (fx-vref-ot-call i z2)
  (fx-vref-ot-f i z2)
) ;define

;; fx_vref_gt：向量是全局变量，索引是参数

(define (fx-vref-gt-f i z2)
  (vector-ref fx-vref-global-vec i)
) ;define

(define (fx-vref-gt-call i z2)
  (fx-vref-gt-f i z2)
) ;define

(define (check-vref-fast-paths rank-vec)
  (check (vector? (fx-vref-ss-call 1 fx-vref-z2)) => #t)
  (check (vector? (fx-vref-st-call 0 rank-vec)) => #t)
  (check (vector? (fx-vref-ts-call rank-vec fx-vref-z2)) => #t)
  (check (vector? (fx-vref-tu-call rank-vec 0)) => #t)
  (check (vector? (fx-vref-ot-call 0 fx-vref-z2)) => #t)
  (check (vector? (fx-vref-gt-call 0 fx-vref-z2)) => #t)
  (check (fx-vref-ss-call 1 fx-vref-z2) => '#(7 7))
  (check (fx-vref-st-call 0 rank-vec) => '#(7 7))
  (check (fx-vref-ts-call rank-vec fx-vref-z2) => '#(7 7))
  (check (fx-vref-tu-call rank-vec 0) => '#(7 7))
  (check (fx-vref-ot-call 0 fx-vref-z2) => '#(7 7))
  (check (fx-vref-gt-call 0 fx-vref-z2) => '#(7 7))

  ;; 索引 5 超过第一维长度 3，但小于平坦长度 6：必须抛出越界错误而非返回平坦元素
  (set! fx-vref-i 5)
  (check-catch 'out-of-range (fx-vref-ss-call 1 fx-vref-z2))
  (check-catch 'out-of-range (fx-vref-st-call 5 rank-vec))
  (check-catch 'out-of-range (fx-vref-ts-call rank-vec fx-vref-z2))
  (check-catch 'out-of-range (fx-vref-tu-call rank-vec 5))
  (check-catch 'out-of-range (fx-vref-ot-call 5 fx-vref-z2))
  (check-catch 'out-of-range (fx-vref-gt-call 5 fx-vref-z2))
  (set! fx-vref-i 0)
) ;define

(check-vref-fast-paths fx-vref-global-vec)

;; 一维向量仍保持原有标量元素快路径（覆盖全部六个变体）

(define fx-vref-1d (vector 10 20 30 40))
(check (fx-vref-tu-call fx-vref-1d 2) => 30)
(check (fx-vref-st-call 2 fx-vref-1d) => 30)

(set! fx-vref-m fx-vref-1d)
(check (fx-vref-ss-call 1 fx-vref-z2) => 10)
(set! fx-vref-m fx-vref-global-vec)

(set! fx-vref-i 1)
(check (fx-vref-ts-call fx-vref-1d fx-vref-z2) => 20)
(set! fx-vref-i 0)

(define fx-vref-ot-1d-f
 ((lambda (v) (lambda (i z2) (vector-ref v i))) fx-vref-1d)
) ;define
(check (fx-vref-ot-1d-f 3 fx-vref-z2) => 40)

(set! fx-vref-global-vec fx-vref-1d)
(check (fx-vref-gt-call 1 fx-vref-z2) => 20)
(set! fx-vref-global-vec fx-vref-m)

(check-report)
