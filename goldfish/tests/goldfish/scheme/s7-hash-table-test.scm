;; hash-table?, weak-hash-table?, hash-table-size, hash-table-key-typer, hash-table-value-typer
;; S7 内置的哈希表类型判断与只读属性访问原语。
;;
;; 语法
;; ----
;; (hash-table? obj)
;; (weak-hash-table? obj)
;; (hash-table-size table)
;; (hash-table-key-typer table)
;; (hash-table-value-typer table)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;; table : hash-table?
;; 哈希表。
;;
;; 返回值
;; ----
;; hash-table?         => boolean?
;; weak-hash-table?    => boolean?
;; hash-table-size     => integer?
;; hash-table-key-typer => #f 或 procedure?
;; hash-table-value-typer => #f 或 procedure?
;;
;; 说明
;; ----
;; 本测试在拆分 s7.c 的 Hash Table 类型判断与只读属性访问前建立回归基线，
;; 覆盖普通哈希表、弱哈希表、带类型约束的哈希表、插入/覆盖/删除后的条目数量、
;; 类型检查器读取、非哈希表参数处理与方法分派。使用 S7 原生哈希表建立基线，
;; 不混用 SRFI-125 的哈希表。

(import (liii check) (liii s7))

(check-set-mode! 'report-failed)

;; ---- hash-table?：非哈希表对象 ----

(check (hash-table? 123) => #f)
(check (hash-table? "abc") => #f)
(check (hash-table? 'foo) => #f)
(check (hash-table? (cons 1 2)) => #f)
(check (hash-table? (inlet)) => #f)
(check (hash-table? #f) => #f)
(check (hash-table? #t) => #f)
(check (hash-table? (vector 1 2 3)) => #f)
(check (hash-table? '()) => #f)

;; ---- 普通哈希表 ----

(define ht (s7-make-hash-table))

(check (hash-table? ht) => #t)
(check (weak-hash-table? ht) => #f)
(check (hash-table-size ht) => 0)

;; ---- 插入、覆盖、设置为 #f 后的条目数量 ----

(s7-hash-table-set! ht 'hello 1)
(check (hash-table-size ht) => 1)

(s7-hash-table-set! ht 'hello 2)
(check (hash-table-size ht) => 1)

(s7-hash-table-set! ht 'hello #f)
(check (hash-table-size ht) => 0)

;; ---- 弱哈希表 ----

(define wht (make-weak-hash-table))

(check (hash-table? wht) => #t)
(check (weak-hash-table? wht) => #t)

;; ---- 带类型约束的哈希表：key-typer 与 value-typer ----

(define tht (s7-make-hash-table 8 eq? (cons symbol? integer?)))

(check (hash-table? tht) => #t)
(check (eq? (hash-table-key-typer tht) symbol?) => #t)
(check (eq? (hash-table-value-typer tht) integer?) => #t)

;; ---- 普通哈希表的 typer 返回 #f ----

(check (hash-table-key-typer ht) => #f)
(check (hash-table-value-typer ht) => #f)

;; ---- 非哈希表参数：type-error ----

(check-catch 'type-error (hash-table-size 123))
(check-catch 'type-error (hash-table-size "abc"))
(check-catch 'type-error (hash-table-key-typer 123))
(check-catch 'type-error (hash-table-value-typer (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-hash-table? (openlet (inlet 'hash-table? (lambda args #t))))
(check (hash-table? o-hash-table?) => #t)

(define o-weak-hash-table? (openlet (inlet 'weak-hash-table? (lambda args #t))))
(check (weak-hash-table? o-weak-hash-table?) => #t)

(define o-plain (openlet (inlet 'x 1)))
(check (hash-table? o-plain) => #f)
(check (weak-hash-table? o-plain) => #f)

(check-report)
