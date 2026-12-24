# (liii cmark stem blocks) 模块函数分类索引

`(liii cmark stem blocks)` 提供 md-stem 转换辅助函数。

## Tab 展开规则

- `expand-line-tabs`：块解析前展开每行前导 tab（CommonMark §2.1 Tabs，Example 1-11）；
  行内 tab 在后续 code/verbatim 上下文中保持字面。
- `expand-tabs-to-spaces`：代码块字面量中的 tab 展开为固定宽度空格（默认 4）。
  背景：Mogan 渲染 code 内容时无法解析字面 tab（`stree->tree` 后丢失），因此在 md-stem 阶段
  就把 tab 展开，避免下游渲染问题。
