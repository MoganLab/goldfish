;; c-object, c-object?, c-object-type, c-object-let, c-object-set-let
;; S7 内置的 C Object 类型与字段访问原语。
;;
;; 语法
;; ----
;; (c-object? obj)
;; (c-object-type obj)
;; (c-object-let obj)
;; (set! (c-object-let obj) let)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。c-object-type 与 c-object-let 仅对 c-object 有意义。
;; let : let?
;; 通过 c-object-let 的 setter 设置的局部环境。
;;
;; 返回值
;; ----
;; c-object?       => boolean?
;; c-object-type   => integer?（c-object 的类型标签）
;; c-object-let    => 关联的 let 环境（默认 rootlet）
;;
;; 说明
;; ----
;; c-object 是 S7 用于承载用户自定义 C 类型（如 syntactic-closure、go 对象、
;; 网络监听器等）的外部对象。本测试在拆分 s7.c 的 C Object 类型判断与字段访问
;; 模块前建立回归基线，覆盖类型判断、类型标签、环境读取与修改、类型隔离、
;; 异常与方法分派。真实 c-object 实例由 make-syntactic-closure 构造（其底层
;; 通过 s7_make_c_object 创建），避免为测试引入新的公开构造接口。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 基础类型判断：非 c-object 对象 ----

(check (c-object? 123) => #f)
(check (c-object? "abc") => #f)
(check (c-object? 'foo) => #f)
(check (c-object? (cons 1 2)) => #f)
(check (c-object? (inlet)) => #f)
(check (c-object? #f) => #f)
(check (c-object? #t) => #f)
(check (c-object? (vector 1 2 3)) => #f)

;; ---- 类型隔离：c-pointer 不是 c-object ----

(check (c-object? (c-pointer 0)) => #f)
(check (c-object? (c-pointer 123 'foo 'bar)) => #f)

;; ---- 真实 c-object：syntactic-closure ----

(define synclo (make-syntactic-closure (rootlet) '() 'x))

(check (c-object? synclo) => #t)
(check (integer? (c-object-type synclo)) => #t)
(check (let? (c-object-let synclo)) => #t)

;; ---- 同类型对象的类型标签一致 ----

(define synclo2 (make-syntactic-closure (rootlet) '() 'y))
(check (= (c-object-type synclo) (c-object-type synclo2)) => #t)
(check (>= (c-object-type synclo) 0) => #t)

;; ---- c-object-let 默认指向传入的环境 ----

(define synclo-cur (make-syntactic-closure (curlet) '() 'x))
(check (let? (c-object-let synclo-cur)) => #t)

;; ---- c-object-let 的 setter 可修改并读回 ----

(define synclo-mut (make-syntactic-closure (rootlet) '() 'x))
(set! (c-object-let synclo-mut) (inlet 'a 1))
(check (let? (c-object-let synclo-mut)) => #t)

;; ---- 非 c-object 参数：c-object-type 与 c-object-let 报 type-error ----

(check-catch 'type-error (c-object-type 123))
(check-catch 'type-error (c-object-type "abc"))
(check-catch 'type-error (c-object-type 'foo))
(check-catch 'type-error (c-object-type (cons 1 2)))
(check-catch 'type-error (c-object-type #f))
(check-catch 'type-error (c-object-type (c-pointer 0)))

(check-catch 'type-error (c-object-let 123))
(check-catch 'type-error (c-object-let "abc"))
(check-catch 'type-error (c-object-let 'foo))
(check-catch 'type-error (c-object-let (cons 1 2)))
(check-catch 'type-error (c-object-let #f))
(check-catch 'type-error (c-object-let (c-pointer 0)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-type (openlet (inlet 'c-object-type (lambda args 99))))
(check (c-object-type o-type) => 99)

(define o-let (openlet (inlet 'c-object-let (lambda args 'my-let))))
(check (c-object-let o-let) => 'my-let)

;; ---- 无对应方法的 openlet：c-object? 返回 #f（不报错） ----

(define o-plain (openlet (inlet 'x 1)))
(check (c-object? o-plain) => #f)

;; ---- c-object? 的方法分派：定义 c-object? 方法时返回 #t ----

(define o-yes (openlet (inlet 'c-object? (lambda args #t))))
(check (c-object? o-yes) => #t)

(check-report)
