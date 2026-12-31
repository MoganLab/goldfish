;; c-pointer-type
;; 返回 C 指针（c-pointer）的类型标记字段。
;;
;; 语法
;; ----
;; (c-pointer-type obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被读取的 C 指针；若非 c-pointer 且未定义同名方法，则抛出 type-error。
;;
;; 返回值
;; ----
;; any?
;; c-pointer 的 type 字段（构造时未指定则为 #f）；当参数为定义了 c-pointer-type 方法的 openlet 时返回方法结果。
;;
;; 说明
;; ----
;; c-pointer-type 是 S7 原生字段访问原语。type 字段可为任意对象（符号、数值、列表等），
;; 常与 c-pointer? 的双参数形式配合检查指针类型。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(check (c-pointer-type (c-pointer 0)) => #f)
(check (c-pointer-type (c-pointer 123 'foo)) => 'foo)
(check (c-pointer-type (c-pointer 123 'foo 'bar)) => 'foo)
(check (c-pointer-type (c-pointer 0 42)) => 42)
(check (c-pointer-type (c-pointer 0 #f "info")) => #f)

(define p-typed (c-pointer 123 'foo 'bar))
(check (c-pointer? p-typed (c-pointer-type p-typed)) => #t)
(check (c-pointer? p-typed 'other) => #f)

;; ---- 异常：非 c-pointer 参数 ----

(check-catch 'type-error (c-pointer-type 123))
(check-catch 'type-error (c-pointer-type 'foo))
(check-catch 'type-error (c-pointer-type "abc"))
(check-catch 'type-error (c-pointer-type (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-type (openlet (inlet 'c-pointer-type (lambda args 'mytype))))
(check (c-pointer-type o-type) => 'mytype)

(check-report)
