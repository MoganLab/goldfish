;; pair?
;; 判断一个对象是否为序对（pair）结构。
;;
;;
;; 语法
;; ----
;; (pair? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意类型的对象，包括原子、序对、列表、向量、字节向量、字符、字符串、符号、过程等。
;;
;; 返回值
;; ----
;; boolean?
;; 如果 obj 是序对类型则返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; 判断一个对象是否为序对的基本谓词函数。序对是 Scheme 中最基础的数据结构，
;; 由两个元素组成，形成一个双向的单元结构。序对可以是显式的点对形式，
;; 如 (a . b)，也可以是非空列表，因为所有非空列表本质上都是由序对链组成的。
;;
;; 说明
;; ----
;; - 空列表 '() 返回 #f
;; - 单元素列表 '(a) 返回 #t（列表由一个序对构成）
;; - 显式点对 (a . b) 返回 #t
;; - 嵌套深度不影响结果：深度嵌套列表都返回 #t
;; - 任意类型的 car/cdr 值不影响返回值判断
;;
;; 说明
;; ----
;; - 时间复杂度：O(1) 恒定时间完成类型检查
;; - 空间复杂度：O(1) 不消耗额外栈空间
;; - 递归深度：0，这是一个基本谓词不会触发递归
;;
;; 说明
;; ----
;; - 数值类型：整数、实数、复数都返回 #f
;; - 符号类型：普通符号和关键字符号都返回 #f
;; - 字符串：所有字符串类型返回 #f
;; - 字符：所有字符类型返回 #f
;; - 布尔值：#t 和 #f 都返回 #f
;; - 过程：所有过程对象返回 #f
;; - 向量和字节向量：返回 #f
;; - 空列表：返回 #f
;; - 非空列表：返回 #t
;; - 点对结构：返回 #t
;;
;; 注意
;; ----
;; - 空列表 '() 不是序对
;; - 字符串、数字、布尔值等原子类型都不是序对
;; - 所有非空列表都被认为是序对，因为列表本质上是由序对链构成的
;; - 这一过程对存储的 car/cdr 值内容不做任何验证

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 测试 pair? 对各种序对结构的判断
(check-true (pair? '(a . b)))
(check-true (pair? '(a b c)))
(check-true (pair? (cons 1 2)))
(check-true (pair? (cons 'a (cons 'b 'c))))
(check-false (pair? 'a))
(check-false (pair? 123))
(check-false (pair? "string"))
(check-false (pair? #t))
(check-false (pair? #f))
;; pair? 边界条件测试补充
;; 基本边界值验证
(check-false (pair? '()))
(check-true (pair? '(single)))
(check-true (pair? (cons 1 '())))
(check-true (pair? '(())))
;; 嵌套深度边界测试
(check-true
  (pair?
    '((((a))))
  ) ;pair?
) ;check-true
(check-true
  (pair? (cons 'a (cons 'b (cons 'c '()))))
) ;check-true
(check-true
  (pair? '(a b (c d (e))))
) ;check-true
;; 数据类型兼容性边界测试
(check-false (pair? 42))
(check-false (pair? 3.14))
(check-false (pair? 1.0+2.0i))
(check-false (pair? #t))
(check-false (pair? #f))
(check-false (pair? "hello"))
(check-false (pair? #\a))
(check-false (pair? 'symbol))
(check-false (pair? 'quote))
(check-false (pair? +))
(check-false (pair? length))
;; 复杂对象边界测试
(check-false (pair? #(1 2 3)))
(check-false (pair? #u8(1 2 3)))
(check-false (pair? (lambda (x) x)))
(check-false (pair? #<eof>))
;; 极端边界测试
(check-true (pair? (cons '() '())))
(check-true (pair? (cons #t #f)))
(check-true (pair? (cons 42 "string")))
(check-true (pair? (cons (cons 1 2) (cons 3 4))))
;; 构造器多样化测试
(check-true (pair? (list 1 2)))
(check-true (pair? (append '(1) '(2))))
(check-true (pair? (cons 'a (list 'b 'c))))
;; 结构性边界验证
(check-false (pair? 'a))
(check-false (pair? 1000000))
(check-false (pair? "中文测试"))
(check-false (pair? #\newline))
;; Improper list 边界验证
(check-true (pair? '(a . b)))
(check-true (pair? '(a b . c)))
(check-true (pair? '(a b c . d)))

(check-report)
