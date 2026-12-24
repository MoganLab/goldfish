# (liii cmark block blockquote) 模块函数分类索引

`(liii cmark block blockquote)` 负责引用块行的判定、收集与去前缀操作。

## 设计说明

- `blockquote-marker-index`：前导空白 ≤ 3 的 `>` 才是引用标记（Example 230）；4 空格及以上是缩进代码（Example 231）。
- `unquote-blockquote-line`：剥掉前导空白 + `>` 标记（占 1 列），后跟至多 1 列可选空白（空格或 tab，Example 6）：
  - 可选空白为空格：剥掉 1 个空格，剩余从起始列 2 展开前导 tab；
  - 可选空白为 tab：保留字符（部分消费 1 列），tab 宽 = `4 - (col mod 4)`，从起始列展开剩余列；
  - 无可选空白：起始列 = `quote-index + 1`，展开剩余前导 tab；
  - 惰性续行（无 `>` 标记）原样返回。
