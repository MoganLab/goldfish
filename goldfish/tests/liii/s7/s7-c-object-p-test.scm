;; s7-c-object?
;; S7 内置的 c-object 类型判断谓词。
;;
;; 语法
;; ----
;; (s7-c-object? obj)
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
;; s7-c-object? 是 S7 内建原语 c-object? 的直接导出，不做额外参数校验或包装。
;; c-object 是 S7 用于承载用户自定义 C 类型的外部对象，测试中用
;; make-syntactic-closure 构造真实实例（底层通过 s7_make_c_object 创建）；
;; c-pointer、普通环境等非 c-object 均返回 #f。
;; 当参数为 openlet 时遵循 S7 的方法分派：定义了 c-object? 方法则调用该方法，
;; 未定义对应方法时返回 #f 而不报错。
;;
;; 参见: c-object-type

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

(check (s7-c-object? 123) => #f)
(check (s7-c-object? "abc") => #f)
(check (s7-c-object? 'foo) => #f)
(check (s7-c-object? (cons 1 2)) => #f)
(check (s7-c-object? (inlet)) => #f)
(check (s7-c-object? #f) => #f)
(check (s7-c-object? #t) => #f)
(check (s7-c-object? (vector 1 2 3)) => #f)

(check (s7-c-object? (c-pointer 0)) => #f)
(check (s7-c-object? (c-pointer 123 'foo 'bar)) => #f)

(check (s7-c-object? (make-syntactic-closure (rootlet) '() 'x)) => #t)

(define o-plain (openlet (inlet 'x 1)))
(check (s7-c-object? o-plain) => #f)

(define o-yes (openlet (inlet 'c-object? (lambda args #t))))
(check (s7-c-object? o-yes) => #t)

(check-report)
