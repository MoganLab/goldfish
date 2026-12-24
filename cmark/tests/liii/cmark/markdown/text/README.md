# (liii cmark markdown text) 模块函数分类索引

`(liii cmark markdown text)` 提供反向渲染的普通文本上下文转义：普通行内、块首、表格单元格与图片替代文本。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/text
```

## 模块职责与文本转义规则

md-stem 反向渲染的普通文本上下文转义：按渲染位置选择需要转义的字符集合，防止文本被
重新识别为 CommonMark 或项目扩展语法（`$..$` 数学、`~~删除线~~`、`:emoji:`、裸链接）。
仅被 `(liii cmark markdown ...)` 内部模块使用。

- `%always-escape-chars`：行内任意位置都需要转义的 ASCII 标点（CommonMark 标记字符
  加项目扩展语法字符）：`\`、`` ` ``、`*`、`_`、`[`、`]`、`<`、`>`，以及 `$`（数学）、
  `~`（删除线）。Emoji 冒号与裸 URL 的 scheme 冒号由 `%escape-with` 中的规则处理。
- `%table-cell-escape-chars`：额外转义管道符 `|`。
- `escape-text`：普通行内文本转义，反斜杠本身在最前，避免二次转义。
- `escape-text-at-line-start`：块首文本（段落第一行、标题等）额外防止 `#` 标题、`-`/`+`/`*`
  列表与分隔线、`>` 引用、`数字.` 列表。行首 `=`/`===` 为 setext h1 下划线，转义首字符；
  数字 + `.`/`)` 开头时转义列表标记字符（如 `123.` → `123\.`）。
- `escape-table-cell-text`：额外转义管道符，其余同普通行内。
- `escape-image-alt-plain-text`：alt 中纯文本不在 Markdown 语法位置，但 `]` 与 `[` 会提前
  终止 alt 需转义，其余标记字符保守转义。

### 内部 `%escape-with` 主循环规则

1. `chars` 集合内的字符直接反斜杠转义。
2. 冒号按上下文规则转义：开启 Emoji shortcode（`:` 后跟 `[a-z0-9_+-]+` 再跟 `:`）或
   开启 URL scheme（冒号后紧跟 `//`）时转义。
3. `&` 在开启实体引用（`&name;` / `&#123;` / `&#x1F;`，即后跟字母或 `#`）时转义为 `\&`，
   避免反向输出后被正向解析重新解码为字符。
4. 列表标记判定与正向解析 `ordered-list-marker-index` 对齐：标记字符 `.` 或 `)` 之后必须是
   空白或行尾，否则只是普通标点（如 `1.1`、`12)item`）不转义。
