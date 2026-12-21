;; semver-satisfies?
;; 判断给定版本是否满足版本范围的全部条件。
;;
;; 语法
;; ----
;; (semver-satisfies? version range)
;;
;; 参数
;; ----
;; version : string
;; 待校验的版本字符串，允许首尾空白与前导 v/V。
;; range : string
;; 版本范围表达式，支持运算符 >、>=、<、<=、= 与裸版本（精确匹配），
;; 多条件以英文逗号分隔，条件之间为 AND 关系。
;;
;; 返回值
;; ----
;; boolean
;; version 满足 range 全部条件且两者均合法时返回 #t；
;; 任一条件不成立、range 非法或 version 非法时返回 #f。
;;
;; 错误处理
;; ----
;; 非法格式不抛错，返回 #f。

(import (liii check) (liii semver))

(check-set-mode! 'report-failed)

;; 裸版本视为精确匹配
(check (semver-satisfies? "1.0.0" "1.0.0") => #t)
(check (semver-satisfies? "1.0.0" "1.0") => #t)          ; 缺省段补零
(check (semver-satisfies? "1.0.0" "1") => #t)
(check (semver-satisfies? "v1.0.0" "1.0.0") => #t)
(check (semver-satisfies? "1.0.1" "1.0.0") => #f)
;; 单个比较运算符
(check (semver-satisfies? "1.0.0" ">=1.0.0") => #t)
(check (semver-satisfies? "1.0.1" ">=1.0.0") => #t)
(check (semver-satisfies? "0.9.0" ">=1.0.0") => #f)
(check (semver-satisfies? "1.0.0" ">1.0.0") => #f)
(check (semver-satisfies? "1.0.1" ">1.0.0") => #t)
(check (semver-satisfies? "1.0.0" "<=1.0.0") => #t)
(check (semver-satisfies? "1.0.1" "<=1.0.0") => #f)
(check (semver-satisfies? "1.0.0" "<1.0.0") => #f)
(check (semver-satisfies? "0.9.0" "<1.0.0") => #t)
(check (semver-satisfies? "1.0.0" "=1.0.0") => #t)
(check (semver-satisfies? "1.0.1" "=1.0.0") => #f)
;; 运算符与版本之间允许空白
(check (semver-satisfies? "1.0.0" ">= 1.0.0") => #t)
;; 多条件（区间）
(check (semver-satisfies? "1.0.0" ">=1.0.0, <2.0.0") => #t)
(check (semver-satisfies? "1.5.0" ">=1.0.0, <2.0.0") => #t)
(check (semver-satisfies? "2.0.0" ">=1.0.0, <2.0.0") => #f) ; 右开
(check (semver-satisfies? "0.9.0" ">=1.0.0, <2.0.0") => #f) ; 左闭
(check (semver-satisfies? "1.0.0" ">=1.0.0, <=2.0.0") => #t)
(check (semver-satisfies? "2.0.0" ">=1.0.0, <=2.0.0") => #t) ; 右闭
(check (semver-satisfies? "2.0.1" ">=1.0.0, <=2.0.0") => #f)
;; 逗号空白
(check (semver-satisfies? "1.0.0" ">= 1.0.0 , < 2.0.0") => #t)
;; 缺省段补零在范围内成立
(check (semver-satisfies? "1.5" ">=1.0.0, <2.0.0") => #t)
;; range 非法时返回 #f
(check (semver-satisfies? "1.0.0" "") => #f)
(check (semver-satisfies? "1.0.0" ">=1.0.0,") => #f)
(check (semver-satisfies? "1.0.0" ">=abc") => #f)
(check (semver-satisfies? "1.0.0" "~1.0.0") => #f)
;; version 非法时返回 #f
(check (semver-satisfies? "abc" ">=1.0.0") => #f)
(check (semver-satisfies? "01.0.0" ">=1.0.0") => #f)

(check-report)
