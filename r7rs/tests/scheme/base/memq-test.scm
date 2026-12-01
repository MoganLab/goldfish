;; memq
;; 使用对象标识（eq?比较）在列表中查找指定符号键。此函数是R7RS标准中针对符号的特殊查找优化。
;;
;;
;; 语法
;; ----
;; (memq symbol lst)
;;
;; 参数
;; ----
;; symbol :
;;     要查找的符号键，类型通常为符号(symbol)，但也支持其他可eq?比较的对象类型。
;;
;; lst : pair?
;;     要搜索的列表或点对结构。可以是普通列表、关联列表或非空列表结构。
;;     空列表可作为参数，但返回#f。
;;
;; 返回值
;; ----
;; list?
;;     若符号在列表中，返回从第一个匹配项开始的子列表（保留原始内存结构）。
;; #f
;;     若未找到指定符号或列表为空。
;;
;; 说明
;; ----
;; 1. 采用 eq? 进行严格对象标识比较（区别于 memv 的 eqv? 比较和 member 的 equal? 比较）
;; 2. 专为符号键设计的最优化查找路径，比 member 和 memv 更高效
;; 3. 成功匹配时返回原始列表的尾部子列表（不是复制的新对象），失败返回 #f
;; 4. 适用于关联列表、谓词列表、环境变量查找，返回结构支持链式操作（cadr、cddr 等）
;; 5. 边界：空列表返回 #f；单元素成功匹配返回单元素列表；重复键返回第一个匹配的尾部子列表
;; 6. 非符号类型兼容性：任何可 eq? 比较的对象均支持（符号、整数/浮点数、字符、布尔、过程、点对、向量、字节向量等）
;; 7. 时间复杂度 O(n) 线性遍历，空间复杂度 O(1)，成功时共享原始列表内存结构
;;
;; 错误处理
;; ----
;; type-error
;;     当参数类型不匹配或数量错误时抛出。
;;
;; 注意
;; ----
;; - eq? 比较严格，等价数值（如整数和浮点数）需为完全相同的对象
;; - 不适用于字符串、数字等需要值比较的场景，按需与 memv/member 互补选择
;; - 不能用于键值对查找（需要 assoc 等更高级函数），返回的是子列表而非特定位置的值
;; - 在需要严格对象标识的场景中优先选择 memq

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; memq 基本功能测试
(check (memq 'a '(a b c)) => '(a b c))
(check (memq 'b '(a b c)) => '(b c))
(check (memq 'c '(a b c)) => '(c))
(check (memq 'd '(a b c)) => #f)
;; 边界值测试
(check (memq '? '()) => #f)
(check (memq 'only '(only)) => '(only))
(check (memq 'single '(single)) => '(single))
(check (memq 'first '(first second third)) => '(first second third))
(check (memq 'last '(first second last)) => '(last))
;; 符号键查找优化测试
(check (memq 'define '(define lambda if)) => '(define lambda if))
(check (memq 'cond '(if else when unless)) => #f)
(check (memq 'car '(cdr cons car)) => '(car))
(check (memq 'procedure '(symbol list number string)) => #f)
;; 重复键边界测试
(check (memq 'repeat '(a b repeat c repeat d)) => '(repeat c repeat d))
(check (memq 'same '(same same same)) => '(same same same))
;; 布尔值边界测试
(check (memq #t '(#t #f #t)) => '(#t #f #t))
(check (memq #f '(#t #f #t)) => '(#f #t))
(check (memq #t '(#f only)) => #f)
;; 字符键测试
(check (memq #\a '(#\b #\a #\c)) => '(#\a #\c))
(check (memq #\x '(#\a #\b #\c)) => #f)
(check (memq #\newline '(a #\newline b)) => '(#\newline b))
;; 数字边界测试
(check (memq 42 '(1 42 3)) => '(42 3))
(check (memq 0 '(0 1 2)) => '(0 1 2))
(check (memq -1 '(0 1 2)) => #f)
(check (memq 100 '(100 200 300)) => '(100 200 300))
;; 特殊符号字符测试
(check (memq 'λ '(λ α β)) => '(λ α β))
(check (memq '$ '(symbol $ delta)) => '($ delta))
;; 过程对象边界测试
(let ((start car) (next cdr) (last cons))
  (check (memq start (list car cdr start)) => (list car cdr start))
  (check (memq next (list cons list)) => #f)
) ;let
;; 复合结构测试
(let ((test-list '(cons list append)))
  (check (memq 'list test-list) => '(list append))
  (check (memq 'other-symbol test-list) => #f)
) ;let
;; 点对结构测试
(check (memq 'center '(left center right top)) => '(center right top))
(check (memq 'middle '(begin middle end)) => '(middle end))
(check (memq 'a '(a b . c)) => '(a b . c))
(check (memq 'b '(a b . c)) => '(b . c))
(check (memq 'c '(a b . c)) => #f)

;; 长度 2、3、4 及其倍数优化特化分支测试
(check (memq 'y '(x y)) => '(y))
(check (memq 'z '(x y)) => #f)
(check (memq 'c '(a b c)) => '(c))
(check (memq 'z '(a b c)) => #f)
(check (memq 'd '(a b c d)) => '(d))
(check (memq 'z '(a b c d)) => #f)
(check (memq 'h '(a b c d e f g h)) => '(h))
(check (memq 'z '(a b c d e f g h)) => #f)

;; 环形列表检测
(let ((lst (list 'p 'q 'r)))
  (set-cdr! (cddr lst) lst)
  (check (car (memq 'q lst)) => 'q)
  (check (memq 'not-found lst) => #f)
) ;let

;; 错误处理测试
(check-catch 'wrong-number-of-args (memq 'a))
(check-catch 'wrong-number-of-args (memq 'a '(a) 'extra))
(check-catch 'type-error (memq 'a 123))
(check-catch 'type-error (memq 'a "string"))

(check-report)
