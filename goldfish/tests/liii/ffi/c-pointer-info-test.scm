;; c-pointer-info
;; 返回 C 指针（c-pointer）的附加信息字段。
;;
;; 语法
;; ----
;; (c-pointer-info obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被读取的 C 指针；若非 c-pointer 且未定义同名方法，则抛出 type-error。
;;
;; 返回值
;; ----
;; any?
;; c-pointer 的 info 字段（构造时未指定则为 #f）；当参数为定义了 c-pointer-info 方法的 openlet 时返回方法结果。
;;
;; 说明
;; ----
;; c-pointer-info 是 S7 原生字段访问原语。info 字段用于存放与指针关联的任意附加数据，
;; 也可通过 c-pointer->list 返回的第三个元素取得。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(check (c-pointer-info (c-pointer 0)) => #f)
(check (c-pointer-info (c-pointer 123)) => #f)
(check (c-pointer-info (c-pointer 123 'foo 'bar)) => 'bar)
(check (c-pointer-info (c-pointer 123 'foo 42)) => 42)
(check (c-pointer-info (c-pointer 0 #f "info")) => "info")

(define p-info (c-pointer 456 'handle '(size 10)))
(check (equal? (c-pointer-info p-info) (list-ref (c-pointer->list p-info) 2)) => #t)

;; ---- 异常：非 c-pointer 参数 ----

(check-catch 'type-error (c-pointer-info 123))
(check-catch 'type-error (c-pointer-info "abc"))
(check-catch 'type-error (c-pointer-info 'foo))
(check-catch 'type-error (c-pointer-info (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-info (openlet (inlet 'c-pointer-info (lambda args 99))))
(check (c-pointer-info o-info) => 99)

(check-report)
