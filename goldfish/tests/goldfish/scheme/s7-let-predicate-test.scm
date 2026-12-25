;; let?, openlet?, funclet?
;; S7 内置的环境类型判断谓词。
;;
;; 语法
;; ----
;; (let? obj)
;; (openlet? obj)
;; (funclet? obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;;
;; 返回值
;; ----
;; let?        => boolean?
;; openlet?     => boolean?
;; funclet?     => boolean?
;;
;; 说明
;; ----
;; 本测试在拆分 s7.c 的 Let 类型判断与环境谓词前建立回归基线，
;; 覆盖普通环境、rootlet、curlet、闭包环境、openlet/coverlet 状态、
;; C 函数的 funclet、非环境对象、异常与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- let?：非环境对象 ----

(check (let? 123) => #f)
(check (let? "abc") => #f)
(check (let? 'foo) => #f)
(check (let? (cons 1 2)) => #f)
(check (let? #f) => #f)
(check (let? #t) => #f)
(check (let? (vector 1 2 3)) => #f)
(check (let? '()) => #f)
(check (let? (inlet 'a 1)) => #t)
(check (let? (rootlet)) => #t)
(check (let? (curlet)) => #t)

;; ---- openlet? ----

(check (openlet? (inlet 'a 1)) => #f)
(check (openlet? (openlet (inlet 'a 1))) => #t)
(check (openlet? (coverlet (openlet (inlet 'a 1)))) => #f)
(check (openlet? (rootlet)) => #f)
(check (openlet? 42) => #f)
(check (openlet? "hello") => #f)

;; ---- funclet? ----

(define make-adder (lambda (n) (lambda (x) (+ x n))))
(define add5 (make-adder 5))

(check (funclet? (inlet 'a 1)) => #f)
(check (funclet? (rootlet)) => #f)
(check (funclet? (curlet)) => #f)
(check (funclet? (funclet add5)) => #t)
;; 无闭包变量的 lambda，其 funclet 退化为 rootlet
(check (funclet? (funclet (lambda (x) x))) => #f)
;; C 函数的 funclet 是 rootlet
(check (funclet? (funclet car)) => #f)
(check (funclet? 42) => #f)
(check (funclet? "hello") => #f)

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-let? (openlet (inlet 'let? (lambda args #t))))
(check (let? o-let?) => #t)

(define o-not-let? (openlet (inlet 'x 1)))
;; openlet 是 let，方法未覆盖时回落到内置判断，返回 #t
(check (let? o-not-let?) => #t)

(define o-openlet?-no (openlet (inlet 'x 1)))
(check (openlet? o-openlet?-no) => #t)

(define o-funclet?-yes (openlet (inlet 'funclet? (lambda args #t))))
(check (funclet? o-funclet?-yes) => #t)

(define o-openlet? (openlet (inlet 'openlet? (lambda args #f))))
(check (openlet? o-openlet?) => #f)

(check-report)
