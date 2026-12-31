;; c-pointer?
;; 判断对象是否为 C 指针（c-pointer），可附带类型标记判断。
;;
;; 语法
;; ----
;; (c-pointer? obj)
;; (c-pointer? obj type)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;; type : any?
;; 可选的指针类型标记；传入时仅当 c-pointer 的类型字段与 type 相等才返回 #t。
;;
;; 返回值
;; ----
;; boolean?
;; obj 为 c-pointer 且类型标记匹配（未传 type 时不检查类型）则返回 #t；
;; 非 c-pointer 时若参数定义了 c-pointer? 方法则返回方法结果，否则返回 #f。
;;
;; 说明
;; ----
;; c-pointer? 是 S7 原生类型判断原语。无 type 参数时只要 obj 是 c-pointer 即返回 #t；
;; 有 type 参数时通过 equal? 比较类型字段。openlet 方法分派仅传入单个参数 obj。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(check (c-pointer? (c-pointer 0)) => #t)
(check (c-pointer? (c-pointer 123)) => #t)
(check (c-pointer? 123) => #f)
(check (c-pointer? "abc") => #f)
(check (c-pointer? 'foo) => #f)
(check (c-pointer? (cons 1 2)) => #f)
(check (c-pointer? (inlet)) => #f)
(check (c-pointer? #f) => #f)

(check (c-pointer? (c-pointer 123 'foo) 'foo) => #t)
(check (c-pointer? (c-pointer 123 'foo) 'bar) => #f)
(check (c-pointer? (c-pointer 123) 'foo) => #f)
(check (c-pointer? (c-pointer 123 'foo) #f) => #f)

(define o-plain (openlet (inlet 'x 1)))
(check (c-pointer? o-plain) => #f)

(define o-yes (openlet (inlet 'c-pointer? (lambda args #t))))
(check (c-pointer? o-yes) => #t)
(check (c-pointer? o-yes 'foo) => #t)

(define p-typed (c-pointer 123 'foo 'bar))
(check (c-pointer? p-typed) => #t)

(check-report)
