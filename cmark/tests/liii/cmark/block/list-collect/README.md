# (liii cmark block list-collect) 模块函数分类索引

`(liii cmark block list-collect)` 负责收集有序/无序列表项、处理续行缩进以及判定列表松紧度。

## 列表项收集与同列表判定

`collect-list-items` 返回 `(cons (cons item-lines-list content-indents) rest)`：

- 分隔线优先于列表项判定，中断列表（Example 60）；缩进不足的顶层分隔线中断列表项（Example 57）。
- 同一列表只收同 marker 类型/定界符的项：换字符/分隔符断成新列表（Example 297/301/302，
  `same-list-marker?` 判定类型与定界符/字符一致）。
- 同列表新项：缩进 `< content-indent` 且同标记（Example 294 vs 295/311）；是标记行但非同一列表
  则结束列表。
- 空行后（`after-blank?`）：空 item 只能被同列表 marker 续接（Example 280/315）；非空 item
  要求缩进 ≥ `content-indent`（Example 257/276/313）。
- `finish-list-item`：剥尾部空行后连同 `content-indent` 与剩余行返回。
- `strip-list-continuation-indent`：剥 `content-indent`，缩进不足的行保持原样交给块解析按段落
  续行处理，避免剥 2 后把 marker 行误判为嵌套列表（Example 312）。

## 列表松紧度判定（list-tightness）

行层面的 tight/loose 判定规则：

1. 围栏代码内的空行不计（Example 318）。
2. 空行后首个非空行是 fence 开行（后续存在同字符、长度 ≥ 开行的匹配闭行，`fence-has-closing?`）
   → 空行位于段落与围栏之间 → loose（Example 263）。
3. 空行前一行是嵌套列表 marker：空行后的行（已剥当前层 `content-indent`）缩进 `< 2`
   （回到当前层段落）才 loose（Example 325），否则属更深层嵌套不计（Example 307/319）。
4. 其余空行：剥 `content-indent` 后 `< 4` 空格（0-1 空格段落或 `>= 4` 空格缩进代码等当前层直接块）
   → loose（Example 258/264/270/316）；剥后 2-3 空格（嵌套 continuation）或 ≥ 4 空格（更深嵌套）不计。
5. item 行尾空行（被 same-list 分支保留）→ loose（Example 306）。

`fence-line?` 用于 tightness 扫描时识别围栏开/闭行（与 `parse-fence-line` 等价判定）；
`fence-length` 为行首缩进后的连续 fence 字符数。
