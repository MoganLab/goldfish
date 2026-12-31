;; c-object-type
;; 返回 C 对象（c-object）的类型标签。
;;
;; 语法
;; ----
;; (c-object-type obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象；若 obj 不是 c-object 且未定义同名方法，则抛出 type-error。
;;
;; 返回值
;; ----
;; integer?
;; c-object 的整数类型标签（同类对象标签一致且非负）；当参数为定义了 c-object-type 方法的 openlet 时返回方法结果。
;;
;; 说明
;; ----
;; c-object-type 为 S7 原生 C Object 字段访问原语。测试中通过 make-syntactic-closure
;; 构造真实 c-object 实例（底层通过 s7_make_c_object 创建）；
;; 非 c-object（含 c-pointer）参数会抛出 type-error，除非参数所属对象定义了同名方法。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(define synclo (make-syntactic-closure (rootlet) '() 'x))
(check (integer? (c-object-type synclo)) => #t)

(define synclo2 (make-syntactic-closure (rootlet) '() 'y))
(check (= (c-object-type synclo) (c-object-type synclo2)) => #t)
(check (>= (c-object-type synclo) 0) => #t)

(check-catch 'type-error (c-object-type 123))
(check-catch 'type-error (c-object-type "abc"))
(check-catch 'type-error (c-object-type 'foo))
(check-catch 'type-error (c-object-type (cons 1 2)))
(check-catch 'type-error (c-object-type #f))
(check-catch 'type-error (c-object-type (c-pointer 0)))

(define o-type (openlet (inlet 'c-object-type (lambda args 99))))
(check (c-object-type o-type) => 99)

(check-report)
