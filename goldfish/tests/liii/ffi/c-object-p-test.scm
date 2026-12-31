;; c-object?
;; 判断对象是否为 C 对象（c-object）。
;;
;; 语法
;; ----
;; (c-object? obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;;
;; 返回值
;; ----
;; boolean?
;; 若 obj 是 c-object，或 obj 上定义了返回真值的 c-object? 方法，则返回 #t；否则返回 #f。
;;
;; 说明
;; ----
;; c-object 是 S7 用于承载用户自定义 C 类型的外部对象，测试中通过
;; make-syntactic-closure 构造真实实例（底层通过 s7_make_c_object 创建）；
;; c-pointer、普通环境等非 c-object 均返回 #f。
;; 当参数为 openlet 时遵循 S7 的方法分派：定义了 c-object? 方法则调用该方法，
;; 未定义对应方法时返回 #f 而不报错。

(import (liii check) (liii ffi))

(check-set-mode! 'report-failed)

(check (c-object? 123) => #f)
(check (c-object? "abc") => #f)
(check (c-object? 'foo) => #f)
(check (c-object? (cons 1 2)) => #f)
(check (c-object? (inlet)) => #f)
(check (c-object? #f) => #f)
(check (c-object? #t) => #f)
(check (c-object? (vector 1 2 3)) => #f)

(check (c-object? (c-pointer 0)) => #f)
(check (c-object? (c-pointer 123 'foo 'bar)) => #f)

(check (c-object? (make-syntactic-closure (rootlet) '() 'x)) => #t)

(define o-plain (openlet (inlet 'x 1)))
(check (c-object? o-plain) => #f)

(define o-yes (openlet (inlet 'c-object? (lambda args #t))))
(check (c-object? o-yes) => #t)

(check-report)
