;; c-pointer, c-pointer?, c-pointer-type, c-pointer-info, c-pointer-weak1/2, c-pointer->list
;; S7 内置的 C 指针对象原语。
;;
;; 语法
;; ----
;; (c-pointer int [type [info [weak1 [weak2]]]])
;; (c-pointer? obj [type])
;; (c-pointer-type obj)
;; (c-pointer-info obj)
;; (c-pointer-weak1 obj)
;; (c-pointer-weak2 obj)
;; (c-pointer->list obj)
;;
;; 参数
;; ----
;; int : integer?
;; 被包装的 C 指针地址（按整数传入）。
;; type : any?
;; 指针的类型标记，可选，默认 #f。
;; info : any?
;; 指针的附加信息，可选，默认 #f。
;; weak1, weak2 : any?
;; 弱引用对象，可选，默认 #f；指向的对象被回收后字段回落为 #f。
;;
;; 返回值
;; ----
;; c-pointer?            => boolean?
;; c-pointer-type/info   => 指针对应字段（默认 #f）
;; c-pointer-weak1/2     => 弱引用字段（默认 #f）
;; c-pointer->list        => (list address type info)
;;
;; 说明
;; ----
;; 这些原语用于在 Scheme 中持有不透明的 C 指针并访问其 type/info/weak 字段。
;; 当参数不是 c-pointer 且所属对象定义了同名方法时，会走方法分派；否则报
;; type-error。本测试在拆分 s7.c 的 C Pointer 访问模块前建立回归基线，
;; 覆盖构造、类型判断、字段访问、弱引用、列表转换、异常与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 基础构造与类型判断 ----

(check (c-pointer? (c-pointer 0)) => #t)
(check (c-pointer? (c-pointer 123)) => #t)
(check (c-pointer? 123) => #f)
(check (c-pointer? "abc") => #f)
(check (c-pointer? 'foo) => #f)
(check (c-pointer? (cons 1 2)) => #f)
(check (c-pointer? (inlet)) => #f)
(check (c-pointer? #f) => #f)

;; ---- 带类型的类型判断 ----

(check (c-pointer? (c-pointer 123 'foo) 'foo) => #t)
(check (c-pointer? (c-pointer 123 'foo) 'bar) => #f)
(check (c-pointer? (c-pointer 123) 'foo) => #f)
(check (c-pointer? (c-pointer 123 'foo) #f) => #f)

;; ---- c-pointer-type ----

(check (c-pointer-type (c-pointer 0)) => #f)
(check (c-pointer-type (c-pointer 123 'foo)) => 'foo)
(check (c-pointer-type (c-pointer 123 'foo 'bar)) => 'foo)

;; ---- c-pointer-info ----

(check (c-pointer-info (c-pointer 0)) => #f)
(check (c-pointer-info (c-pointer 123)) => #f)
(check (c-pointer-info (c-pointer 123 'foo 'bar)) => 'bar)
(check (c-pointer-info (c-pointer 123 'foo 42)) => 42)

;; ---- c-pointer-weak1 / c-pointer-weak2 ----

(check (c-pointer-weak1 (c-pointer 0)) => #f)
(check (c-pointer-weak2 (c-pointer 0)) => #f)
(check (c-pointer-weak1 (c-pointer 123 't 'i (cons 1 2))) => (cons 1 2))
(check (c-pointer-weak2 (c-pointer 123 't 'i #f (cons 3 4))) => (cons 3 4))

;; 弱引用字段可独立设置其一
(check (c-pointer-weak2 (c-pointer 123 't 'i (cons 1 2))) => #f)
(check (c-pointer-weak1 (c-pointer 123 't 'i #f (cons 3 4))) => #f)

;; ---- c-pointer->list ----

(check (c-pointer->list (c-pointer 0)) => (list 0 #f #f))
(check (c-pointer->list (c-pointer 123 'foo 'bar)) => (list 123 'foo 'bar))

;; ---- type 也可为任意对象（不只是符号） ----

(check (c-pointer-type (c-pointer 0 42)) => 42)
(check (c-pointer-info (c-pointer 0 #f "info")) => "info")

;; ---- 异常：非 c-pointer 参数 ----

(check-catch 'type-error (c-pointer-info 123))
(check-catch 'type-error (c-pointer-type 123))
(check-catch 'type-error (c-pointer-weak1 123))
(check-catch 'type-error (c-pointer-weak2 123))
(check-catch 'type-error (c-pointer->list 123))
(check-catch 'type-error (c-pointer-info "abc"))
(check-catch 'type-error (c-pointer-type 'foo))
(check-catch 'type-error (c-pointer-weak1 (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-info (openlet (inlet 'c-pointer-info (lambda args 99))))
(check (c-pointer-info o-info) => 99)

(define o-type (openlet (inlet 'c-pointer-type (lambda args 'mytype))))
(check (c-pointer-type o-type) => 'mytype)

(define o-weak1 (openlet (inlet 'c-pointer-weak1 (lambda args 'w1))))
(check (c-pointer-weak1 o-weak1) => 'w1)

(define o-weak2 (openlet (inlet 'c-pointer-weak2 (lambda args 'w2))))
(check (c-pointer-weak2 o-weak2) => 'w2)

;; 无方法且非 c-pointer 的 openlet：c-pointer? 返回 #f（不报错）

(define o-plain (openlet (inlet 'x 1)))
(check (c-pointer? o-plain) => #f)

;; ---- 优化路径：(let? (c-pointer-weak1 ...)) 等同于类型判断 ----
;; 该路径在 s7 优化器中对 c-pointer-weak1 特殊处理，必须保持等价。

(check (let? (c-pointer-weak1 (c-pointer 123))) => #f)
(check
  (pair? (c-pointer-weak1 (c-pointer 123 #f #f (cons 1 2))))
  =>
  #t
) ;check

;; ---- c-pointer? 带 type 参数与 c-pointer-type 的一致性 ----

(define p-typed (c-pointer 123 'foo 'bar))
(check (c-pointer? p-typed (c-pointer-type p-typed)) => #t)
(check (c-pointer? p-typed 'other) => #f)

(check-report)
