;; render-block
;; 渲染单个已校验块节点为行列表。
;;
;; 语法
;; ----
;; (render-block node)
;;
;; 参数
;; ----
;; node : pair
;; 块节点。
;;
;; 返回值
;; ----
;; list
;; 行字符串列表。
;;
;; 错误处理
;; ----
;; 节点非法或尚未支持时抛出 md-stem-error。

(import (scheme base))
(import (liii check))
(import (liii cmark markdown blocks))

(check-set-mode! 'report-failed)

(check-true (procedure? render-block))

(check (render-block '(p "正文")) => '("正文"))
(check (render-block '(h2 "标题")) => '("## 标题"))
;; ATX 标题首行位于 "# " 之后，不是块首：内容中的 1. / - 不转义
;; （> 仍由普通行内转义保留，CommonMark 通用转义字符）
(check (render-block '(h2 "1. 相关文档")) => '("## 1. 相关文档"))
(check (render-block '(h1 "- 列表？")) => '("# - 列表？"))
(check (render-block '(h1 "> 引用？")) => '("# \\> 引用？"))
;; setext 标题首行处于块首：仍按块首转义
(check (render-block '(h2 "- x" (soft-break) "y")) => '("\\- x" "y" "---"))
(check (render-block '(thematic-break)) => '("---"))
(check-catch 'md-stem-error (render-block '(unknown-block "x")))

(check-report)
