# (liii cmark markdown inline) 模块函数分类索引

`(liii cmark markdown inline)` 递归渲染全部行内节点，按上下文参数表达块首、表格单元格、图片替代文本等差异。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/inline
```

## 模块职责与行内渲染约定

md-stem 反向渲染的行内层：递归渲染字符串与 em/strong/code/link/image/换行/数学/HTML/Emoji
等全部行内节点，按上下文参数表达块首、表格单元格、图片替代文本等差异，返回字符串。
仅被 `(liii cmark markdown ...)` 内部模块使用。

### 渲染上下文

- `normal`：普通行内位置（`render-inlines`）。
- `line-start`：行首，首字符影响块级识别，如 `#`、`-`、`1.`（`render-inlines-at-line-start`，
  首项若为纯文本按块首规则转义）。
- `table-cell`：表格单元格，额外转义管道符，不考虑行首规则（`render-table-cell-inlines`）。
- 图片替代文本：`render-image-alt-items` 中文本片段按 alt 规则转义，math/emoji 保留语义结构。
- 内部 `%render-inline-items` 的 context 还包括 `paragraph-line-start` 与 `paragraph`；
  保留参数 `delims` 不再使用，定界符由 `prev`/`inner`/`next` 推断。

### 段落行内渲染与状态循环

`render-paragraph-inlines` 把 soft-break 渲染为换行、line-break 渲染为两空格加换行，
输出多行文本，换行后的首个文本项按行首规则转义：

- 贯穿 `prev` 状态以检测相邻强调定界冲突；`line-start` 上下文持续到第一个非空渲染片段
  （空串项不消耗行首状态）。换行后 `prev` 与 `line-start` 均重置。
- `first-line-start?` 指定首行是否处于块首（需块首转义）：段落与 setext 标题首行处于
  真实块首，传 `#t`；ATX 标题首行位于 `"# "` 之后，不是块首，传 `#f`，避免标题内容中的
  `1.` / `-` / `>` 等被当作列表/引用标记转义。换行后的续行仍是真实行首，
  `%render-paragraph-loop` 会重置为 `#t`，不受此参数影响。
- `%render-paragraph-item` 返回 `(渲染结果 . 是否为换行节点)`；换行节点行首输出空串，
  非换行节点按上下文渲染并贯穿 `prev`/`next`。

### 内部分派与强调定界选择

- `%render-inline-items-state` 贯穿 `prev`（前一已渲染片段）与 `next`（后一原始项）：
  `line-start` 上下文持续到首个非空渲染片段（空串项不消耗行首状态）。`prev` 用于判断
  开标记与前文冲突，`next` 用于判断闭标记与后文冲突（特别是下划线闭标记右侧）。
  纯文本按上下文转义并检查尾部 `!` 与紧随链接的图片语法冲突；结构节点先校验再渲染。
- 强调家族策略：递归渲染内部内容（同样贯穿 `prev`/`next` 状态），再根据内部首尾字符、
  前文 `prev` 与后文 `next` 在星号（`*` / `**`）与下划线（`_` / `__`）两个家族之间选择
  外层定界符，避免相邻标记合并成更长游程。先试星号（无字母数字边界限制），不可行时试
  下划线，两者都不可行才报错。
- `choose-em-delim`（单字符 `em`）：在 `*` 与 `_` 之间二选一。
  - inner 尾部星号游程若为 1 个，会与闭标记 `*` 合并为 `**`（被识别为粗体闭），故改用 `_`；
    尾部 2 个以上星号（闭合的粗体）与外层 `*` 合并为 `***`，仍能正确解析为 em+strong，可继续用 `*`。
  - 前文 `prev` 尾为 `*` 时开标记合并，同样改用 `_`。
  - 下划线额外要求开/闭标记两侧非字母数字（`prev-tail` 为空或非字母数字，且 `next-head`
    为空或非字母数字）。
- `choose-strong-delim`（双字符 `strong`）：在 `**` 与 `__` 之间二选一。inner 尾部只要有
  星号游程就会与闭标记 `**` 合并为更长游程（`***` 等）干扰粗体边界，故改用 `__`；
  前文 `prev` 尾为 `*` 同样改用 `__`。
- `next-first-char`：纯字符串取其首字符，结构节点难以预估返回 `#f`（保守认为右侧无字母
  数字限制触发；`#f` 表示行末或未知）。

### 相邻语法冲突防护

- `escape-bang-before-link-text`：文本以 `!` 结尾且后一原始项为 link 时，把尾 `!` 转义为 `\!`，
  防止 `!` 与链接的 `[` 合并为图片语法（正向可达：`\![t](/u)` 解析为 `(p "!" (link ...))`）。
- `%render-strikeout`（删除线）：`prev` 尾为 `~`（前一个删除线尾）时与 `~~` 开标记合并为 `~~~`
  或更长游程会破坏删除线边界，需报错。
- 链接自动链接化 `link-autolink?`：仅当 title 为空、children 全为纯字符串、且 url 满足
  CommonMark autolink 语法（合法 `scheme:url` 或 `mailto:合法 email`）且不含空白/控制字符/`<`/`>`/`\\`
  时，输出 `<url>` 形式自动链接；其余按内联形式 `[文本](url "标题")` 输出。
  - `autolink-scheme-url?`：`scheme:rest` 不含空白/控制/`<`/`>`/`\`，scheme 以字母开头后跟字母数字与 `+`、`.`、`-`。
  - `autolink-email?`：包含且仅包含一个 `@`，local 与 domain 非空且不含非法字符。
  - `mailto:` 链接用 `<text>` 形式（重新解析后 url 仍为 `mailto:text`），其余 `url==text` 用 `<url>` 形式。
  - `escape-autolink-destination`：转义 `<`、`>` 与反斜杠；`escape-link-destination`：
    URL 含空格或 `<>` 时用 `<...>` 包裹并转义内部 `<` `>`，否则转义括号；`escape-link-title` 转义 `"` 与 `\`。
- `%render-code-span`：表格单元格上下文中管道符转义为 `\|` 防止拆分单元格。注意：正向解析中
  `\|` 进入代码字面量，因此含 `|` 的代码内容在表格内无法语义无损往返（正向转换也不可能产生该结构）。
- 数学、HTML、Emoji：行内数学统一用 `$...$` 输出，内容含 `$` 时改用 `\(...\)`；原始行内 HTML
  按字面输出；Emoji 按 shortcode 输出。
