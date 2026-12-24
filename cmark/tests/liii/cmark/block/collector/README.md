# (liii cmark block collector) 模块函数分类索引

`(liii cmark block collector)` 提供 markdown-block 记录及块级结构收集总入口。

## 设计说明

- 块起始判定：`block-start?` 判定段落中断（不含 setext，由 `collect-paragraph-lines` 处理）；
  `line-starts-block?` 做单行块起始判定（惰性续行用，不含 table 的多行检查）；
  `line-ends-open-paragraph?` 递归剥掉 `>` / 列表标记后判定是否为开放段落行
  （`> > foo` 的最内层段落仍开放 → 允许惰性续行，Example 250/292；4 空格及以上为缩进代码块，段落不开放，Example 236）。
- 引用块惰性续行（`collect-blockquote-lines-with-lazy`，Example 232/233/238/247/250/251）：
  最后一个 `>` 行的最内层段落仍开放、且候选行不开启新块时，无 `>` 行并入引用。
  惰性续行不能成为 setext 下划线（Example 93），需 `escape-lazy-setext-line` 转义为段落文本。
- 段落收集（`collect-paragraph-lines`）返回 `(list 段落行 rest underline-紧跟?)`：
  - underline 须紧跟段落末行（Example 81/95）；空行后的 `---` 是 hr 而非 underline（Example 104）；
    空白行结束段落（Example 227）；多行段落 + underline → setext 标题（Example 81/82/95）。
  - 段落续行前导空白全部去掉（Example 49）；末行行尾空白剥离（Example 226，`collected` 为逆序，末行在 `car`）。
