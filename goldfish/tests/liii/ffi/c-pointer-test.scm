;; c-pointer
;; 由整数地址构造 C 指针（c-pointer），可附带类型标记、附加信息与弱引用字段。
;;
;; 语法
;; ----
;; (c-pointer int)
;; (c-pointer int type)
;; (c-pointer int type info)
;; (c-pointer int type info weak1)
;; (c-pointer int type info weak1 weak2)
;;
;; 参数
;; ----
;; int : integer?
;; 被包装的 C 指针地址（按整数传入）。
;; type : any?
;; 可选的指针类型标记，默认为 #f。
;; info : any?
;; 可选的附加信息，默认为 #f。
;; weak1, weak2 : any?
;; 可选的弱引用字段，默认为 #f。
;;
;; 返回值
;; ----
;; c-pointer
;; 新构造的 C 指针对象，可用 c-pointer? 判断。
;;
;; 说明
;; ----
;; c-pointer 是 S7 原生构造原语。type、info 可为任意对象（不限于符号）；
;; 当第一个参数不是整数且其环境定义了 c-pointer 方法时，走方法分派；否则抛出 type-error。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

;; ---- 基础构造与默认字段 ----

(define p0 (c-pointer 0))
(check (c-pointer? p0) => #t)
(check (c-pointer-type p0) => #f)
(check (c-pointer-info p0) => #f)
(check (c-pointer->list p0) => (list 0 #f #f))

(check (c-pointer->list (c-pointer 123)) => (list 123 #f #f))
(check (c-pointer->list (c-pointer 123 'foo)) => (list 123 'foo #f))
(check (c-pointer->list (c-pointer 123 'foo 'bar)) => (list 123 'foo 'bar))

;; ---- type 与 info 可以是任意对象 ----

(check (c-pointer-type (c-pointer 0 42)) => 42)
(check (c-pointer-info (c-pointer 0 #f "info")) => "info")
(check (c-pointer->list (c-pointer 7 '(list 1 2) '(a b))) => (list 7 '(list 1 2) '(a b)))

;; ---- 弱引用字段不参与 c-pointer->list ----

(define p-weak (c-pointer 123 't 'i (cons 1 2) (cons 3 4)))
(check (c-pointer? p-weak 't) => #t)
(check (c-pointer->list p-weak) => (list 123 't 'i))

;; ---- 异常与方法分派 ----

(check-catch 'type-error (c-pointer "123"))
(check-catch 'type-error (c-pointer 'foo))

(define o-cptr (openlet (inlet 'c-pointer (lambda args (cons 'made-by-method args)))))
(check (pair? (c-pointer o-cptr 1 2)) => #t)

(check-report)
