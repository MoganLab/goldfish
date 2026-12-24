# (liii cmark block heading-code) 模块函数分类索引

`(liii cmark block heading-code)` 负责 ATX/Setext 标题与围栏/缩进代码块的判定与收集。

## 设计说明

- 围栏行 `parse-fence-line` 返回 `(list 字符 长度 缩进 info)` 或 `#f`；反引号围栏的 info
  不能含反引号（Example 138/145）；info 取首个单词（Example 143）。闭合行要求前导空白 ≤ 3、
  同字符 run 长度 ≥ fence-len、其余全为空白（`fenced-code-block-end?`）。
- 缩进代码块：`unindent-code-line` 剥掉 4 空格或 1 个 tab；内容行剥 `min(行缩进, 围栏缩进)`
  （`strip-code-indent`，Example 131-133）。缩进代码块跨空白行连续（Example 85/110/111）：
  空行后首个非空行仍是缩进行时空白行并入块内。
- setext 下划线 `setext-underline?`：前导空白 ≤ 3，去空白后 ≥ 1 个连续 `=` 或 `-`
  （至少 1 个即可，如 Example 83 的 `Foo\n=`）。
- ATX 标题：前导空白 ≤ 3 仍识别为标题（Example 68），4 空格及以上不是标题（Example 70）。
  标题内容去掉 marker 后空白；`strip-atx-closing-sequence` 保留结尾 `#` 序列（Example 71/72/73/79），
  若 `#` 序列前有空白则压缩为 1 个空格。
- 列表项中断段落：空 item 不能中断（Example 285）；有序列表起始数必须为 1（Example 304）。
