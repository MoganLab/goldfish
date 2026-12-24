# (liii cmark block line) 模块函数分类索引

`(liii cmark block line)` 提供空白行、分隔线与前导制表符展开工具。

## 模块职责与 Tabs 展开规则

行级判定工具（markdown 块级解析共用）。

`expand-leading-tabs`（CommonMark §2.1 Tabs）：tab 仅在前导（参与块结构的）空白处按 4 列
tab stop 展开为空格；行内 tab 在代码/普通文本中保持字面（Example 1-3/8 代码块内 tab 原样）。

- 逐字符消费前导空格与 tab，tab 展开到下一个 4 的倍数列，遇到首个非空白字符停止。
- `start-col` 是该行首个字符的虚拟列（容器前缀消费后，如 blockquote 剥 `>` 后从 col 2 展开）。
- tab 宽度 = `4 - (column mod 4)`，从起始列起算，与 cmark `S_advance_offset` 列追踪一致
  （部分消费的 tab 剩余列数等于其完整宽度，展开结果相同，Example 6/7）。

`thematic-break-line?`：一行 3 个及以上相同的 `*`/`-`/`_`（可夹空白），前导空白 ≤ 3。
