# (liii cmark block list) 模块函数分类索引

`(liii cmark block list)` 提供列表标记解析、任务列表判定与缩进剥除工具。

## 列表标记解析规则

- 有序标记 `ordered-list-marker-index`：1-9 位数字 + `.` 或 `)`，后跟空白或行尾（行尾是空 item，Example 283）。
- 列表项内容 body（`list-marker-body`）按列展开前导 tab（Example 7），模拟 cmark list marker
  padding（`blocks.c open_new_blocks`）：设 marker 后前导空白列数 `i`（展开后的空格数）：
  - 全空白（空 item）→ body 为空；
  - `i >= 5`：padding = `matched + 1`，只消费 1 列（空格剥掉；tab 部分消费保留，从新列展开剩余列，
    与 `add_line` 物化一致）；
  - `1 <= i < 5`：padding = `matched + i`，前导空白全部消费。
- `list-marker-content-indent`（规范 W+N / W+1）：marker 后 1-4 空格 → marker 宽 + 空格数
  （首个非空白列）；5+ 空格或空 item（marker 后全空白/行尾）→ marker 宽 + 1。
- `empty-list-item?`：空 item（marker 后无内容）不能中断段落（Example 285）。
- `same-list-item?`：同类型 + 同定界符/字符，且缩进 `<` 前项 `content-indent` 才属同一列表
  （Example 294 缩进 = `content-indent` → 嵌套；Example 295/310/311 缩进 `<` → 同级）。
