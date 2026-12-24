# (liii cmark inline link) 模块函数分类索引

`(liii cmark inline link)` 提供链接与图片的目标地址、标题、括号匹配及代码跨度跳过工具。

## 链接与 code span 解析约定

- `string-find-char` 复用 `(liii string)` 的 `string-index`（签名一致）。
- code span 不参与 emphasis/strong/link 的 delimiter 匹配（CommonMark §6.3）。`code-span-end`
  在 `pos` 处是 backtick run 且其后存在等长 run 时返回结束位置（不含闭合 run），否则 `#f`。
- label 扫描跳过规则：
  - 反斜杠转义字符跳过（Example 194 `[Foo*bar\]]`）；
  - code span 内的 `]` 不算 label 结束（Example 342）；
  - raw HTML / autolink 内的 `]`、`[` 不算 label 边界（Example 524/526/538，`skip-html-or-autolink`）。
- `link-stop-char?`：链接目标终止字符为 `<` 或换行（§3.14）；HTML 标签/autolink 结束位置跳过 label 扫描。
- `decode-link-dest`：destination 先解码反斜杠转义与字符引用，再 percent-encode（Example 32/33）。
  title 解码统一在 `(liii cmark common)` 的 `decode-title-escapes`。
