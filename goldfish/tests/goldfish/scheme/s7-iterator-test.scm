;; iterator-at-end?, iterator-sequence
;; S7 内置的迭代器状态访问原语（iterator?、iterate、make-iterator 的用例已迁移至
;; (liii iterator) 对应的单元测试）。
;;
;; 语法
;; ----
;; (iterator-at-end? iter)
;; (iterator-sequence iter)
;;
;; 参数
;; ----
;; iter : iterator?
;; 迭代器实例。
;;
;; 返回值
;; ----
;; iterator-at-end?  => boolean?
;; iterator-sequence => sequence?
;;
;; 说明
;; ----
;; 本测试保留 iterator-at-end? 与 iterator-sequence 的回归基线，
;; 覆盖列表、向量、字符串迭代器的迭代结束状态、原始序列身份、
;; 异常与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 列表迭代器 ----

(define list-iter (make-iterator (list 7)))

(check (eq? (iterator-sequence list-iter) (iterator-sequence list-iter)) => #t)
(check (iterator-at-end? list-iter) => #f)
(check (iterate list-iter) => 7)
(check (iterator-at-end? list-iter) => #f)
(check (eof-object? (iterate list-iter)) => #t)
(check (iterator-at-end? list-iter) => #t)
;; 重复读取已结束的迭代器仍然返回 eof 且保持 at-end
(check (eof-object? (iterate list-iter)) => #t)
(check (iterator-at-end? list-iter) => #t)

;; ---- 空列表迭代器：刚创建即到达末尾 ----

(define empty-list-iter (make-iterator (list)))

(check (iterator-at-end? empty-list-iter) => #t)
(check (eof-object? (iterate empty-list-iter)) => #t)

;; ---- 空向量迭代器：首次 iterator-at-end? 返回 #f，读取后才到达末尾 ----

(define empty-vec-iter (make-iterator (vector)))

(check (iterator-at-end? empty-vec-iter) => #f)
(check (eof-object? (iterate empty-vec-iter)) => #t)
(check (iterator-at-end? empty-vec-iter) => #t)

;; ---- 字符串迭代器：返回字节字符 ----

(define str-iter (make-iterator "ab"))

(check (eq? (iterator-sequence str-iter) (iterator-sequence str-iter)) => #t)
(check (iterate str-iter) => #\a)
(check (iterate str-iter) => #\b)
(check (iterator-at-end? str-iter) => #f)
(check (eof-object? (iterate str-iter)) => #t)
(check (iterator-at-end? str-iter) => #t)

;; ---- 向量迭代器：iterator-sequence 返回原始序列对象 ----

(define vec (vector 1 2 3))
(define vec-iter (make-iterator vec))

(check (eq? (iterator-sequence vec-iter) vec) => #t)

;; ---- 非迭代器参数：iterator-at-end? 与 iterator-sequence 报 type-error ----

(check-catch 'type-error (iterator-at-end? 123))
(check-catch 'type-error (iterator-at-end? "abc"))
(check-catch 'type-error (iterator-at-end? 'foo))
(check-catch 'type-error (iterator-at-end? (cons 1 2)))
(check-catch 'type-error (iterator-at-end? (inlet)))

(check-catch 'type-error (iterator-sequence 123))
(check-catch 'type-error (iterator-sequence "abc"))
(check-catch 'type-error (iterator-sequence 'foo))
(check-catch 'type-error (iterator-sequence (cons 1 2)))
(check-catch 'type-error (iterator-sequence (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-sequence (openlet (inlet 'iterator-sequence (lambda args 42))))
(check (iterator-sequence o-sequence) => 42)

(define o-at-end (openlet (inlet 'iterator-at-end? (lambda args #t))))
(check (iterator-at-end? o-at-end) => #t)

(check-report)
