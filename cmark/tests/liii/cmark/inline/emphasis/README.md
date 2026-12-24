# (liii cmark inline emphasis) 模块函数分类索引

`(liii cmark inline emphasis)` 提供 CommonMark 强调定界符左右翼（flanking）判定逻辑。

## 强调定界匹配规则（CommonMark §6.2）

- 右翼（right-flanking）：前非空白，且（前非标点 或 后是空白/标点）；行首/行尾计为空白。
  判定基于整个 delimiter run。
- `marker-run-len`：连续相同 marker（`*` 或 `_`）run 长度；`find-marker-run-start` 从 `pos` 回退到 run 开头。
- `intraword-run?`：`_` run 前后均非空白且非标点才算 intraword（Example 386-388；空格/标点两侧不算）。
- `emph-start?`：匹配奇数 run（1/3/5...）且仅在 run 开头触发：`***` 先拆单 `*` 作外层 em，
  内层 `**` 递归 strong（Example 413/416）。
- `strong-start?`：匹配偶数 run（2/4/6...）：`****` = `strong(strong(...))`（Example 417）。
- `backslash-escaped-at?`：前一个字符是 `\` 且该 `\` 未被转义时 `pos` 处字符被转义
  （Example 437/440/449/452）。
