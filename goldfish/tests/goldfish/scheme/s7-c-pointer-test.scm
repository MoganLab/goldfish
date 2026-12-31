;; c-pointer-weak1, c-pointer-weak2
;; S7 内置的 C 指针弱引用字段访问原语（c-pointer、c-pointer?、c-pointer-type、
;; c-pointer-info、c-pointer->list 的用例已迁移至 (liii ffi) 对应单元测试）。
;;
;; 语法
;; ----
;; (c-pointer-weak1 obj)
;; (c-pointer-weak2 obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被访问的 C 指针。
;;
;; 返回值
;; ----
;; c-pointer-weak1/2 => 弱引用字段（默认 #f）
;;
;; 说明
;; ----
;; 当参数不是 c-pointer 且所属对象定义了同名方法时，会走方法分派；否则报
;; type-error。本测试保留弱引用字段访问、异常与方法分派的回归基线。

(import (liii check))

(check-set-mode! 'report-failed)

(check (c-pointer-weak1 (c-pointer 0)) => #f)
(check (c-pointer-weak2 (c-pointer 0)) => #f)
(check (c-pointer-weak1 (c-pointer 123 't 'i (cons 1 2))) => (cons 1 2))
(check (c-pointer-weak2 (c-pointer 123 't 'i #f (cons 3 4))) => (cons 3 4))

;; 弱引用字段可独立设置其一
(check (c-pointer-weak2 (c-pointer 123 't 'i (cons 1 2))) => #f)
(check (c-pointer-weak1 (c-pointer 123 't 'i #f (cons 3 4))) => #f)

;; ---- 异常：非 c-pointer 参数 ----

(check-catch 'type-error (c-pointer-weak1 123))
(check-catch 'type-error (c-pointer-weak2 123))
(check-catch 'type-error (c-pointer-weak1 (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-weak1 (openlet (inlet 'c-pointer-weak1 (lambda args 'w1))))
(check (c-pointer-weak1 o-weak1) => 'w1)

(define o-weak2 (openlet (inlet 'c-pointer-weak2 (lambda args 'w2))))
(check (c-pointer-weak2 o-weak2) => 'w2)

;; ---- 优化路径：(let? (c-pointer-weak1 ...)) 等同于类型判断 ----
;; 该路径在 s7 优化器中对 c-pointer-weak1 特殊处理，必须保持等价。

(check (let? (c-pointer-weak1 (c-pointer 123))) => #f)
(check
  (pair? (c-pointer-weak1 (c-pointer 123 #f #f (cons 1 2))))
  =>
  #t
) ;check

(check-report)
