;; semver-range-valid?
;; 判断版本范围字符串是否合法。多条件以英文逗号分隔，条件之间为 AND 关系。
;;
;; 语法
;; ----
;; (semver-range-valid? range)
;;
;; 参数
;; ----
;; range : string
;; 版本范围表达式，支持运算符 >、>=、<、<=、= 与裸版本（精确匹配），
;; 多条件以英文逗号分隔，条件之间为 AND 关系。
;;
;; 返回值
;; ----
;; boolean
;; 合法返回 #t，非法返回 #f。空串、非字符串、空条件、非法版本号均返回 #f。
;;
;; 错误处理
;; ----
;; 非法格式不抛错，返回 #f。

(import (liii check) (liii semver))

(check-set-mode! 'report-failed)

;; 裸版本视为精确匹配
(check (semver-range-valid? "1.0.0") => #t)
(check (semver-range-valid? "v1.0.0") => #t)
;; 单个比较运算符
(check (semver-range-valid? ">=1.0.0") => #t)
(check (semver-range-valid? ">1.0.0") => #t)
(check (semver-range-valid? "<=1.0.0") => #t)
(check (semver-range-valid? "<1.0.0") => #t)
(check (semver-range-valid? "=1.0.0") => #t)
;; 运算符与版本之间允许空白
(check (semver-range-valid? ">= 1.0.0") => #t)
(check (semver-range-valid? "> 1.0.0") => #t)
;; 多条件以逗号分隔，允许空白
(check (semver-range-valid? ">=1.0.0, <2.0.0") => #t)
(check (semver-range-valid? ">=1.0.0,<2.0.0") => #t)
(check (semver-range-valid? ">= 1.0.0 , < 2.0.0") => #t)
;; 闭区间
(check (semver-range-valid? ">=1.0.0, <=2.0.0") => #t)
;; 三个条件
(check (semver-range-valid? ">=1.0.0, <2.0.0, !=1.5.0") => #f) ; != 不支持
;; 非法：空串、空条件、非法运算符、非法版本号
(check (semver-range-valid? "") => #f)
(check (semver-range-valid? "  ") => #f)
(check (semver-range-valid? ">=1.0.0,") => #f)            ; 尾随空条件
(check (semver-range-valid? ",>=1.0.0") => #f)            ; 前导空条件
(check (semver-range-valid? ">=1.0.0,,<2.0.0") => #f)     ; 中间空条件
(check (semver-range-valid? ">=1.0.0 <2.0.0") => #f)       ; 空格不作为分隔
(check (semver-range-valid? ">=") => #f)                  ; 缺版本号
(check (semver-range-valid? ">= ") => #f)                 ; 缺版本号
(check (semver-range-valid? "~1.0.0") => #f)              ; 不支持的运算符
(check (semver-range-valid? ">=abc") => #f)               ; 非法版本
(check (semver-range-valid? ">=1.2.3.4") => #f)           ; 超过三段
(check (semver-range-valid? ">=01.0.0") => #f)            ; 前导零
(check (semver-range-valid? "1.0.0, >=abc") => #f)         ; 部分非法
;; 非字符串
(check (semver-range-valid? 100) => #f)
(check (semver-range-valid? #f) => #f)

(check-report)
