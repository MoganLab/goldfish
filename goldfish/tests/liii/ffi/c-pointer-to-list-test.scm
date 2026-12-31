;; c-pointer->list
;; 将 C 指针（c-pointer）转换为包含地址、类型标记和附加信息的列表。
;;
;; 语法
;; ----
;; (c-pointer->list obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被转换的 C 指针；若非 c-pointer 且未定义同名方法，则抛出 type-error。
;;
;; 返回值
;; ----
;; list?
;; 三元列表 (address type info)，其中 address 为整数地址，type 与 info 为指针的对应字段。
;;
;; 说明
;; ----
;; c-pointer->list 是 S7 原生原语，返回的新列表包含指针的原始地址（整数）以及 type、info 字段，
;; 不包含 weak1/weak2 弱引用字段。非 c-pointer 参数在定义了同名方法时走方法分派。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(check (c-pointer->list (c-pointer 0)) => (list 0 #f #f))
(check (c-pointer->list (c-pointer 123)) => (list 123 #f #f))
(check (c-pointer->list (c-pointer 123 'foo)) => (list 123 'foo #f))
(check (c-pointer->list (c-pointer 123 'foo 'bar)) => (list 123 'foo 'bar))
(check (c-pointer->list (c-pointer -1)) => (list -1 #f #f))

;; ---- 弱引用字段不出现在结果列表中 ----

(define p-weak (c-pointer 123 't 'i (cons 1 2) (cons 3 4)))
(check (c-pointer->list p-weak) => (list 123 't 'i))

;; ---- 结果列表元素与字段访问器一致 ----

(define p-fields (c-pointer 789 'handle "extra"))
(check (list-ref (c-pointer->list p-fields) 1) => (c-pointer-type p-fields))
(check (list-ref (c-pointer->list p-fields) 2) => (c-pointer-info p-fields))

;; ---- 异常与方法分派 ----

(check-catch 'type-error (c-pointer->list 123))
(check-catch 'type-error (c-pointer->list 'foo))
(check-catch 'type-error (c-pointer->list (inlet)))

(define o-list (openlet (inlet 'c-pointer->list (lambda args (list 1 'custom 'info)))))
(check (c-pointer->list o-list) => (list 1 'custom 'info))

(check-report)
