;; symbol?, keyword?, gensym?, syntax?, symbol->string, keyword->symbol
;; S7 内置的符号与关键字类型判断及字段访问原语。
;;
;; 语法
;; ----
;; (symbol? obj)
;; (keyword? obj)
;; (gensym? obj)
;; (syntax? obj)
;; (symbol->string sym)
;; (keyword->symbol key)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;; sym : symbol?
;; 符号。
;; key : keyword?
;; 关键字。
;;
;; 返回值
;; ----
;; symbol?  => boolean?
;; keyword? => boolean?
;; gensym?  => boolean?
;; syntax?  => boolean?
;;
;; 说明
;; ----
;; 本测试在拆分 s7.c 的 Symbol/Keyword 类型判断及字段访问前建立回归基线，
;; 覆盖符号、关键字（同时是 symbol）、gensym 唯一性、syntax 对象、
;; 符号名读取、字符串转换、非符号参数处理与方法分派。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- symbol?：非符号对象 ----

(check (symbol? 123) => #f)
(check (symbol? "abc") => #f)
(check (symbol? (cons 1 2)) => #f)
(check (symbol? #f) => #f)
(check (symbol? #t) => #f)
(check (symbol? (vector 1 2 3)) => #f)
(check (symbol? '()) => #f)
(check (symbol? 'foo) => #t)

;; ---- keyword?：关键字同时是 symbol ----

(check (keyword? :test) => #t)
(check (keyword? 'symbol) => #f)
(check (keyword? "string") => #f)
(check (keyword? 123) => #f)
(check (keyword? #t) => #f)
(check (keyword? '()) => #f)
(check (and (keyword? :x) (symbol? :x)) => #t)

;; ---- gensym?：gensym 唯一性 ----

(define a (gensym))
(define b (gensym))

(check (gensym? a) => #t)
(check (gensym? b) => #t)
(check (symbol? a) => #t)
(check (eq? a b) => #f)
(check (gensym? 'foo) => #f)
(check (gensym? :x) => #f)
(check (gensym? 123) => #f)
(check (gensym? "abc") => #f)

;; ---- syntax? ----

(check (syntax? (symbol->value 'lambda)) => #t)
(check (syntax? 123) => #f)
(check (syntax? "abc") => #f)
(check (syntax? 'foo) => #f)

;; ---- symbol->string：符号名读取 ----

(check (symbol->string 'hello) => "hello")
(check (symbol->string :keyword) => ":keyword")
(check (string->symbol "world") => 'world)
(check (keyword->symbol :test) => 'test)

;; ---- 非符号参数：symbol->string 与 keyword->symbol 报 type-error ----

(check-catch 'type-error (symbol->string 123))
(check-catch 'type-error (symbol->string "abc"))
(check-catch 'type-error (keyword->symbol 123))
(check-catch 'type-error (keyword->symbol 'foo))
(check-catch 'type-error (keyword->symbol "abc"))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-symbol? (openlet (inlet 'symbol? (lambda args #t))))
(check (symbol? o-symbol?) => #t)

(define o-keyword? (openlet (inlet 'keyword? (lambda args #t))))
(check (keyword? o-keyword?) => #t)

(define o-gensym? (openlet (inlet 'gensym? (lambda args #t))))
(check (gensym? o-gensym?) => #t)

(define o-syntax? (openlet (inlet 'syntax? (lambda args #t))))
(check (syntax? o-syntax?) => #t)

(define o-no-method (openlet (inlet 'x 1)))
(check (symbol? o-no-method) => #f)
(check (keyword? o-no-method) => #f)
(check (gensym? o-no-method) => #f)
(check (syntax? o-no-method) => #f)

(check-report)
