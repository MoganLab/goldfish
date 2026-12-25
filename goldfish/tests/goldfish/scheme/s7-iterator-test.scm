;; iterator?, iterator-at-end?, iterator-sequence, iterate, make-iterator
;; S7 内置的迭代器类型判断与状态访问原语。
;;
;; 语法
;; ----
;; (iterator? obj)
;; (iterator-at-end? iter)
;; (iterator-sequence iter)
;; (iterate iter)
;; (make-iterator seq [carrier])
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;; iter : iterator?
;; 迭代器实例。
;; seq : sequence?
;; 可迭代的序列（list、vector、string、hash-table、let 等）。
;;
;; 返回值
;; ----
;; iterator?         => boolean?
;; iterator-at-end?  => boolean?
;; iterator-sequence => sequence?
;; iterate           => any?（序列中的下一个元素，到达末尾返回 eof）
;;
;; 说明
;; ----
;; 本测试在拆分 s7.c 的 Iterator 类型判断与状态访问模块前建立回归基线，
;; 覆盖列表、向量、字符串迭代器、空序列、迭代结束状态、原始序列身份、
;; 重复读取已结束的迭代器、异常与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 非迭代器对象的类型判断 ----

(check (iterator? 123) => #f)
(check (iterator? "abc") => #f)
(check (iterator? 'foo) => #f)
(check (iterator? (cons 1 2)) => #f)
(check (iterator? (inlet)) => #f)
(check (iterator? #f) => #f)
(check (iterator? #t) => #f)
(check (iterator? (vector 1 2 3)) => #f)
(check (iterator? '()) => #f)

;; ---- 列表迭代器 ----

(define list-iter (make-iterator (list 7)))

(check (iterator? list-iter) => #t)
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

(check (iterator? empty-list-iter) => #t)
(check (iterator-at-end? empty-list-iter) => #t)
(check (eof-object? (iterate empty-list-iter)) => #t)

;; ---- 空向量迭代器：首次 iterator-at-end? 返回 #f，读取后才到达末尾 ----

(define empty-vec-iter (make-iterator (vector)))

(check (iterator? empty-vec-iter) => #t)
(check (iterator-at-end? empty-vec-iter) => #f)
(check (eof-object? (iterate empty-vec-iter)) => #t)
(check (iterator-at-end? empty-vec-iter) => #t)

;; ---- 字符串迭代器：返回字节字符 ----

(define str-iter (make-iterator "ab"))

(check (iterator? str-iter) => #t)
(check (eq? (iterator-sequence str-iter) (iterator-sequence str-iter)) => #t)
(check (iterate str-iter) => #\a)
(check (iterate str-iter) => #\b)
(check (iterator-at-end? str-iter) => #f)
(check (eof-object? (iterate str-iter)) => #t)
(check (iterator-at-end? str-iter) => #t)

;; ---- 向量迭代器：iterator-sequence 返回原始序列对象 ----

(define vec (vector 1 2 3))
(define vec-iter (make-iterator vec))

(check (iterator? vec-iter) => #t)
(check (eq? (iterator-sequence vec-iter) vec) => #t)

;; ---- 多元素迭代器逐个消费 ----

(define multi-iter (make-iterator (list 1 2 3)))

(check (iterate multi-iter) => 1)
(check (iterate multi-iter) => 2)
(check (iterate multi-iter) => 3)
(check (iterator-at-end? multi-iter) => #f)
(check (eof-object? (iterate multi-iter)) => #t)
(check (iterator-at-end? multi-iter) => #t)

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

(define o-iterator? (openlet (inlet 'iterator? (lambda args #t))))
(check (iterator? o-iterator?) => #t)

(define o-not-iterator? (openlet (inlet 'x 1)))
(check (iterator? o-not-iterator?) => #f)

(define o-sequence (openlet (inlet 'iterator-sequence (lambda args 42))))
(check (iterator-sequence o-sequence) => 42)

(define o-at-end (openlet (inlet 'iterator-at-end? (lambda args #t))))
(check (iterator-at-end? o-at-end) => #t)

(check-report)
