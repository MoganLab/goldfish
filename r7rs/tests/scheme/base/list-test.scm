;; list
;; 通过给定元素构建一个新的列表。该函数是R7RS标准的基本列表构造函数之一。
;;
;;
;; 语法
;; ----
;; (list obj ...)
;;
;; 参数
;; ----
;; obj ... : any
;; 任意数量和类型的对象，包括符号、数字、字符串、布尔值、列表、向量、字节向量、字符、过程等。
;;
;; 返回值
;; ----
;; list?
;; 返回一个新的列表，包含所有参数obj按顺序排列。空参数返回空列表'()。
;;
;; 说明
;; ----
;; 1. list是构建新列表的首选构造函数，将任意数量和类型的参数组合成列表
;; 2. 返回的是新创建的对象，与输入参数不会共享内存结构
;; 3. 接受任意类型的参数，包括嵌套列表、复杂对象等特殊类型
;; 4. 空参数调用返回空列表'()，单参数创建单元素列表
;; 5. 与cons不同，list构造的是统一结构的列表
;;
;; 说明
;; ----
;; - 空参数：返回空列表'()
;; - 单参数：返回单元素列表
;; - 同类型参数：保持类型一致性
;; - 多类型混合：允许任意类型组合
;; - 嵌套结构：正确处理子列表嵌套
;; - 极大参数数量：支持大量参数构造
;; - 重复元素：保留每个实例
;;
;; 说明
;; ----
;; - 时间复杂度：O(n)，与参数数量成正比
;; - 空间复杂度：O(n)，新列表消耗内存与参数数量成正比
;; - 内存分配：创建新的序对对象，不共享输入参数
;; - 深层嵌套：支持深层结构不影响性能
;;
;; 说明
;; ----
;; - 数值类型：整数、实数、复数、有理数
;; - 字符串：任意长度和内容字符串
;; - 字符：任意字符包括Unicode
;; - 符号：普通符号及关键字符号
;; - 布尔值：#t和#f支持
;; - 列表：空列表和任意嵌套列表
;; - 向量：任意维度和内容的向量
;; - 字节向量：任意字节序列
;; - 过程：内置过程和自定义过程
;; - 复合对象：对象组合的任意嵌套
;;
;; 注意
;; ----
;; - 参数传递是值传递，复杂对象会复制引用
;; - 极大参数列表可能导致内存不足
;; - 不支持单独设置元素值，如需精确控制需使用cons

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; list 基本构造功能测试
(check (list) => '())
(check (list 'a) => '(a))
(check (list 1 2 3) => '(1 2 3))
(check (list "hello") => '("hello"))
;; 边界条件测试
(check (list) => '())
(check (list 'single) => '(single))
(check (list 'a 'b 'c 'd) => '(a b c d))
;; 数据类型兼容性测试
(check (list 42 3.14 1/2 1.0+2.0i) => '(42 3.14 1/2 1.0+2.0i))
(check (list #t #f) => '(#t #f))
(check (list #\a #\b #\c) => '(#\a #\b #\c))
(check (list "hello" "world") => '("hello" "world"))
(check (list 'symbol1 'symbol2 'keyword:) => '(symbol1 symbol2 keyword:))
;; 嵌套结构测试
(check (list '() '() '()) => '(() () ()))
(check (list '(a b) '(c d)) => '((a b) (c d)))
(check (list (list 1 2) (list 3 4)) => '((1 2) (3 4)))
;; 复杂对象测试
(check (list #(1 2 3) #u8(255 128)) => '(#(1 2 3) #(255 128)))
(check (list #t #f) => '(#t #f))
(check (list 1 2 3) => '(1 2 3))
;; 混合类型测试
(check (list 'symbol 42 "text" #\c #t #(1 2))
  =>
  '(symbol 42 "text" #\c #t #(1 2))
) ;check
(check (list 'a 1 "hello" '(sub list) #t 3.14)
  =>
  '(a 1 "hello" (sub list) #t 3.14)
) ;check
;; 极大参数数量测试
(check (list 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20)
  =>
  '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20)
) ;check
;; 重复元素测试
(check (list 'a 'a 'a) => '(a a a))
(check (list 1 1 1 1) => '(1 1 1 1))
(check (list "test" "test") => '("test" "test"))
;; Unicode和特殊字符测试
(check (list "中文" "测试" "字符串") => '("中文" "测试" "字符串"))
(check (list #\中 #\文) => '(#\中 #\文))
;; 深层嵌套结构测试
(check (list (list (list 'a)) (list 'b)) => '(((a)) (b)))
(check (list '() (list '() (list 'a))) => '(() (() (a))))
;; 性能验证：大列表构造
(check (length (list 'a
                 'b
                 'c
                 'd
                 'e
                 'f
                 'g
                 'h
                 'i
                 'j
                 'k
                 'l
                 'm
                 'n
                 'o
                 'p
                 'q
                 'r
                 's
                 't
                 'u
                 'v
                 'w
                 'x
                 'y
                 'z
               ) ;list
       ) ;length
  =>
  26
) ;check
;; 错误测试 - 参数类型验证
(check (list 123) => '(123))
(check (list "string") => '("string"))
(check (list #t) => '(#t))
;; 构造后操作验证
(let ((constructed (list 1 2 3 4 5)))
  (check (length constructed) => 5)
  (check (list? constructed) => #t)
  (check (list-ref constructed 2) => 3)
) ;let
;; 独立对象验证 - 确认不与参数共享
(let ((a 'original) (b "test") (c #t))
  (let ((result (list a b c)))
    (check (equal? result '(original "test" #t)) => #t)
    (check (not (eq? result a)) => #t)
    (check (not (eq? result b)) => #t)
  ) ;let
) ;let
;; 参数传递验证测试

(define (test-list-wrapper . args)
  (apply list args)
) ;define
(check (test-list-wrapper 1 2 3) => '(1 2 3))
(check (test-list-wrapper 'a 'b 'c 'd) => '(a b c d))
(check (test-list-wrapper) => '())
;; 针对优化器特化 1、2、3 参数及 0、4 参数特化的验证
(check (list) => '())
(check (list 1) => '(1))
(check (list 1 2) => '(1 2))
(check (list 1 2 3) => '(1 2 3))
(check (list 1 2 3 4) => '(1 2 3 4))

;; 在局部绑定与表达式中调用优化特化
(let ((x 10))
  (check (list x) => '(10))
) ;let
(let ((x 10) (y 20))
  (check (list x y) => '(10 20))
) ;let
(let ((x 10) (y 20) (z 30))
  (check (list x y z) => '(10 20 30))
) ;let

;; 验证作为闭包体内的返回值

(define (make-triple a b c)
  (list a b c)
) ;define
(check (make-triple 'p 'q 'r) => '(p q r))

(define (make-pair a b)
  (list a b)
) ;define
(check (make-pair 'x 'y) => '(x y))

(define (make-single a)
  (list a)
) ;define
(check (make-single 'k) => '(k))

(check-report)
