# (liii cmark inline escape) 模块函数分类索引

`(liii cmark inline escape)` 负责反斜杠转义与硬换行判定。

## 反斜杠转义规则

- `backslash-escapable-char?`：反斜杠只能转义 ASCII 标点，不能转义空格（Example 13 的 `\` 后空格）。
- `decode-backslash-escapes-in-string`：把字符串里的反斜杠转义规约为最终字符（用于 URL/title/info 等非行内上下文）。
