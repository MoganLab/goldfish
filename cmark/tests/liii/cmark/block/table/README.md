# (liii cmark block table) 模块函数分类索引

`(liii cmark block table)` 负责 GFM 表格块的识别与收集。

## 表格行切分规则（GFM）

- `starts-with-bar?` 判定行首是否为 `|`（表格行标记）。
- `split-table-line`：行内按未转义 `|` 切分单元格，code span 不保护管道（`\|` 转义仍有效）；
  超出表头列数的单元格由 `normalize-table-row` 丢弃。
