;; alist-ref/default
;; 在关联列表中按键查找值，找不到时返回默认值。
;;
;; 语法
;; ----
;; (alist-ref/default alist key default)
;; (alist-ref/default alist key default =)
;;
;; 参数
;; ----
;; alist : list
;; 关联列表。
;;
;; key : any
;; 要查找的键。
;;
;; default : any
;; 键不存在时返回的默认值。
;;
;; = : procedure 可选
;; 自定义比较过程，默认使用eqv?。
;;
;; 返回值
;; ----
;; any
;; 返回匹配值；当键不存在时返回default。
;;
;; 注意
;; ----
;; 这个接口不会抛出`key-error`，而是直接返回默认值。
;;
;; 错误处理
;; ----
;; type-error 当alist不是关联列表时抛出。

(import (scheme base) (liii alist) (liii check))

(check-set-mode! 'report-failed)

(check (alist-ref/default '((a . 1)) 'a 2) => 1)
(check (alist-ref/default '((a . 1)) 'b 2) => 2)
(check (alist-ref/default '(("a" . 1)) "a" 2 string=?) => 1)
(check (alist-ref/default '(("a" . 1)) "b" 2 string=?) => 2)

;; 第一个参数不是 alist 时抛出 type-error
(check-catch 'type-error (alist-ref/default 1 'a 2))
(check-catch 'type-error (alist-ref/default "not-an-alist" 'a 2))
(check-catch 'type-error (alist-ref/default '(1 2 3) 'a 2))
(check-catch 'type-error (alist-ref/default '((a . 1) 2) 'a 2))
(check-catch 'type-error (alist-ref/default 1 'a 2 eqv?))
(check-catch 'type-error (alist-ref/default '(1 2 3) 'a 2 eqv?))

(check-report)
