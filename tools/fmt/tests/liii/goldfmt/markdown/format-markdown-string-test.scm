;; format-markdown-string
;; 通过 Markdown -> md-stem -> Markdown 转换格式化文本，表格按显示宽度对齐。
;;
;; 语法
;; ----
;; (format-markdown-string source)
;;
;; 参数
;; ----
;; source : string? Markdown 源码。
;;
;; 返回值
;; ------
;; string? 规范化后的 Markdown 源码。

(import (scheme base) (liii check) (liii goldfmt markdown))

(check-set-mode! 'report-failed)

(define unformatted "| Name | Description |\n|:--|--:|\n| a | b |\n")

(define formatted
  "| Name | Description |\n| :--- | ----------: |\n| a    | b           |\n"
) ;define

(check (format-markdown-string unformatted) => formatted)
;; 格式化必须幂等。
(check (format-markdown-string formatted) => formatted)

;; string-length 是字节长度，中文列宽仍应由 cmark 的终端宽度计算对齐。
(check (format-markdown-string "| 名称 | 值 |\n|:---|---:|\n| 甲 | 1 |\n")
  =>
  "| 名称 | 值  |\n| :--- | --: |\n| 甲   | 1   |\n"
) ;check

;; 支持表格单元格中的行内节点。
(check (format-markdown-string "| A | B |\n|---|---|\n| **x** | [y](u) |\n")
  =>
  "| A     | B      |\n| ----- | ------ |\n| **x** | [y](u) |\n"
) ;check

(check (format-markdown-string "") => "")
(check-true (procedure? format-markdown-string))

;; 行首 “数字.数字” 不是有序列表标记，往返后应保持原样（不转义为 1\.1）

(define numeric-dot "1.1\n")
(check (format-markdown-string numeric-dot) => numeric-dot)
;; 幂等：再次格式化不变化
(check (format-markdown-string (format-markdown-string numeric-dot))
  =>
  numeric-dot
) ;check
;; 多个数字点号连续也保持原样
(check (format-markdown-string "1.2.3\n") => "1.2.3\n")
;; 超过 9 位数字不是有序列表标记，保持原样
(check (format-markdown-string "1234567890. text\n") => "1234567890. text\n")
;; ATX 标题内容中的有序列表形态不转义（首行位于 "# " 之后，非块首）

(define atx-heading "## 1. title\n")
(check (format-markdown-string atx-heading) => atx-heading)
(check (format-markdown-string "# - item\n") => "# - item\n")
;; > 是 CommonMark 通用转义字符，标题内仍转义
(check (format-markdown-string "# > quote\n") => "# \\> quote\n")

(check-report)
