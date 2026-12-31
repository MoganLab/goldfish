;; iterator-sequence
;; S7 内置的迭代器原始序列访问原语（iterator?、iterate、make-iterator 与
;; iterator-at-end? 的用例已迁移至 (liii iterator) 对应的单元测试）。
;;
;; 语法
;; ----
;; (iterator-sequence iter)
;;
;; 参数
;; ----
;; iter : iterator?
;; 迭代器实例。
;;
;; 返回值
;; ----
;; iterator-sequence => sequence?
;;
;; 说明
;; ----
;; 本测试保留 iterator-sequence 的回归基线，覆盖列表、向量、字符串迭代器的
;; 原始序列身份、异常与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 列表迭代器 ----

(define list-iter (make-iterator (list 7)))

(check (eq? (iterator-sequence list-iter) (iterator-sequence list-iter)) => #t)
(check (iterate list-iter) => 7)

;; ---- 字符串迭代器 ----

(define str-iter (make-iterator "ab"))

(check (eq? (iterator-sequence str-iter) (iterator-sequence str-iter)) => #t)

;; ---- 向量迭代器：iterator-sequence 返回原始序列对象 ----

(define vec (vector 1 2 3))
(define vec-iter (make-iterator vec))

(check (eq? (iterator-sequence vec-iter) vec) => #t)

;; ---- 非迭代器参数：iterator-sequence 报 type-error ----

(check-catch 'type-error (iterator-sequence 123))
(check-catch 'type-error (iterator-sequence "abc"))
(check-catch 'type-error (iterator-sequence 'foo))
(check-catch 'type-error (iterator-sequence (cons 1 2)))
(check-catch 'type-error (iterator-sequence (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-sequence (openlet (inlet 'iterator-sequence (lambda args 42))))
(check (iterator-sequence o-sequence) => 42)

(check-report)
