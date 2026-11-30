;; memv
;; 使用对象值比较（eqv?比较）在列表中查找指定元素。此函数是R7RS标准中专门针对数值、字符等基础数据类型的优化查找函数。
;;
;;
;; 语法
;; ----
;; (memv element lst)
;;
;; 参数
;; ----
;; element : any
;;     要查找的元素，可以是符号、字符、数字、布尔值等基础类型数据。特别适合用作标准数值和字符的查找。
;;
;; lst : pair?
;;     要搜索的列表或点对结构。可以是普通列表、数值列表、字符列表等，空列表可作为参数但返回#f。
;;
;; 返回值
;; ----
;; list?
;;     若元素在列表中找到，返回从第一个匹配项开始的子列表（保留原始内存结构，通常称为查找结果的"尾部"）。
;; #f
;;     若未找到指定元素或列表为空。
;;
;; 说明
;; ----
;; 1. 采用 eqv? 进行精确值比较（区别于 memq 的 eq? 比较和 member 的 equal? 比较），
;;    能正确处理数值等价性（如整数 42 与浮点 42.0 等价）
;; 2. 专为数值、字符等基础数据类型设计的优化查找路径，比 memq/member 在数值/字符场景更高效
;; 3. 成功匹配返回原始列表的尾部子列表（不创建新对象），失败返回 #f
;; 4. 边界：空列表返回 #f；单元素成功匹配返回单元素列表；重复元素返回第一个匹配的尾部子列表
;; 5. 时间复杂度 O(n) 线性遍历，空间复杂度 O(1)，成功时共享原始列表内存结构
;; 6. 支持类型：数值（整数/浮点/复数/有理数）、字符（ASCII 与 Unicode 全集、含控制字符）、布尔、符号、点对/嵌套列表等
;; 7. **memv vs memq**：memv 用 eqv?（数值和字符最优），memq 用 eq?（符号最优）
;; 8. **memv vs member**：memv 用 eqv?（基础类型最优），member 用 equal?（复合对象最优）
;; 9. 应用矩阵：数值/字符 → memv；符号 → memq；字符串/复合对象 → member
;;
;; 错误处理
;; ----
;; type-error
;;     当参数类型不匹配或参数数量错误时抛出。
;;
;; 注意
;; ----
;; - 查找的核心价值在于数值和字符类型的高效处理，是这类场景的首选
;; - 调用结果的子列表形式为后续链式操作（cadr、cddr 等）提供便捷接口
;; - 对数值运算产生的动态数据（如 map 生成的数值列表查找）非常有用
;; - 不能查找嵌套列表内部的数值或字符元素，仅限顶层列表结构
;; - 不支持模糊匹配，需要精确值匹配；复杂条件查找需配合 filter 等组合使用
;; - 与 memq 和 member 共同组成 R7RS 三个标准查找函数的三位一体架构

(import (liii check))
(import (liii list))
(import (scheme base))

(check-set-mode! 'report-failed)

;; memv 基本功能测试
(check (memv 1 '(1 2 3)) => '(1 2 3))
(check (memv 2 '(1 2 3)) => '(2 3))
(check (memv 3 '(1 2 3)) => '(3))
(check (memv 4 '(1 2 3)) => #f)
;; 空列表边界测试
(check (memv 0 '()) => #f)
(check (memv #\a '()) => #f)
(check (memv #t '()) => #f)
;; 单元素列表边界测试
(check (memv 42 '(42)) => '(42))
(check (memv 100 '(single)) => #f)
(check (memv 3.14 '(3.14)) => '(3.14))
;; 数值类型边界测试
(check (memv 0 '(0 1 2 3)) => '(0 1 2 3))
(check (memv -42 '(-42 0 42)) => '(-42 0 42))
(check (memv 42 '(-42 0 42)) => '(42))
(check (memv 3.14159 '(2.71 3.14159 1.414)) => '(3.14159 1.414))
(check (memv 1.5 '(1.0 1.5 2.0)) => '(1.5 2.0))
;; 字符类型边界测试
(check (memv #\a '(#\b #\a #\c)) => '(#\a #\c))
(check (memv #\b '(#\c #\b #\a)) => '(#\b #\a))
(check (memv #\newline '(a b c)) => #f)
(check (memv #\space '(#\tab #\space #\newline)) => '(#\space #\newline))
;; 基本字符测试
(check (memv #\a '(#\b #\a #\c)) => '(#\a #\c))
(check (memv #\A '(#\A #\B #\C)) => '(#\A #\B #\C))
;; 布尔值边界测试
(check (memv #t '(#f #t #f)) => '(#t #f))
(check (memv #f '(#t #f #t)) => '(#f #t))
(check (memv #t '(#f only)) => #f)
;; 符号类型测试（确保eqv?正确处理符号）
(check (memv 'symbol '(other symbol test)) => '(symbol test))
(check (memv '中文符号 '(关键字 中文符号 测试))
  =>
  '(中文符号 测试)
) ;check
;; 重复值处理测试
(check (memv 42 '(10 20 42 42 42)) => '(42 42 42))
(check (memv #\a '(x y z #\a #\a)) => '(#\a #\a))
;; 复数类型边界测试
(check (memv 1.0+2.0i '(0.0+1.0i 1.0+2.0i 3.0+4.0i)) => '(1.0+2.0i 3.0+4.0i))
(check (memv 0.0 '(1.0+1.0i 2.0+2.0i)) => #f)
;; 有理数边界测试
(check (memv 1/2 '(1/3 1/2 2/3)) => '(1/2 2/3))
(check (memv 3/4 '(1/2 1/4)) => #f)
;; 极端边界值测试
(check (memv 2147483647 '(2147483646 2147483647 2147483648))
  =>
  '(2147483647 2147483648)
) ;check
(check (memv -2147483648 '(-2147483649 -2147483648 -2147483647))
  =>
  '(-2147483648 -2147483647)
) ;check
;; 浮点数精度测试
(check (memv 0.0001 '(0.0 0.0001 0.0002)) => '(0.0001 0.0002))
(check (memv 9999.999 '(9999.998 9999.999 10000.0)) => '(9999.999 10000.0))
;; 混合类型列表测试
(check (memv 42 '("string" 42 #\a #t)) => '(42 #\a #t))
(check (memv #\x '(x y z #\x symbol 3.14)) => '(#\x symbol 3.14))
;; 嵌套结构中的顶层查找
(check (memv 1 '((1 2) 3 4)) => #f)
(check (memv 3 '((1 2) 3 4)) => '(3 4))
;; 大列表性能验证
(check (memv 15 '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20))
  =>
  '(15 16 17 18 19 20)
) ;check
(check (memv 999 (make-list 5 999)) => '(999 999 999 999 999))
(check (memv 20 (append '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19) '(20)))
  =>
  '(20)
) ;check
;; 构造器函数结果测试
(check (memv 2 (list 1 2 3 4 5)) => '(2 3 4 5))
(check
  (memv 2.5 (cons 1.0 (cons 2.5 (cons 3.0 '()))))
  =>
  '(2.5 3.0)
) ;check
;; 向量与字符混合测试
(check (memv 3.14 '(#(1 2) 3.14 #\a "test")) => '(3.14 #\a "test"))
;; 错误参数类型测试
(check-catch 'type-error (memv 0 "not a list"))
(check-catch 'type-error (memv 0 123))
(check-catch 'type-error (memv 0 #t))
;; 参数数量错误测试
(check-catch 'wrong-number-of-args (memv))
(check-catch 'wrong-number-of-args (memv 1))
(check-catch 'wrong-number-of-args (memv 1 '(1 2 3) "extra argument"))

(check-report)
