# (liii tui editor view) 模块函数索引

`(liii tui editor view)` 提供行编辑器的文本行渲染、光标视觉位置折行换算、软件光标（反显/竖线/方块）绘制与有效排版宽度计算。

使用时导入：

```scheme
(import (liii tui editor view))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc render-editor-lines
```

## 函数分类索引

### 视觉排版与渲染
- `render-editor-lines` - 渲染编辑器文本行（带光标样式与占位符）
- `render-line-with-cursor` - 绘制单行文本上的软件光标
- `editor-visual-cursor` - 将逻辑光标坐标换算为折行后的视觉行与显示列
- `%editor-layout-width` - 计算扣除光标预留列后的有效排版宽度

## 设计说明

### 布局宽度与 autowrap 规避

`%editor-layout-width`：无 padding 时预留最后一列给光标，对齐上游 pi
`editor.ts` 的 `layoutWidth = contentWidth - 1` 设计。内容永不写满整行，
避免真实终端写满最后一列后进入 autowrap 待换行状态、随后的清行序列
擦掉最后一列字符（Windows 上吞字）。`width <= 1` 时原样返回：0 是测试与
初始化的哨兵宽度。

### `render-line-with-cursor` 软件光标绘制

- `focused?` 指示是否聚焦；`cursor-style` 为 `'inverse`（反显）、`'bar`
  （竖线 `|`）、`'block`（方块或反显）、`'hardware`（不画软件光标，由硬件
  光标指示）。
- `col` 是显示列（宽字符占多列）：按显示宽度扫描定位光标字符，与
  `editor-visual-cursor` 产出的显示列语义一致；折行会去掉行尾空格，渲染行
  可能短于光标列：`col` 超出行尾时先补空格到光标列，再画反显方块/竖线
  （Issue 1218：输入空格后软件方块光标必须随后移，而不是钉在 trim 后的
  文本末尾）。返回 `(before cursor-char after)`，`cursor-char` 为 `#f` 表示
  `col` 超出行尾。
- 第 i 个字符的显示区间为 `[prefix(i), prefix(i+1))`：`col` 落在区间内说明
  光标压在该字符上（宽字符取其左边界）。末字符之后无内容时 `utf8-substring`
  的 start 必须小于字符数，越界取空串会抛 out-of-range。
- `col` 超出渲染行行尾时补空格到光标列，补齐宽度按 before 的显示宽度差
  计算（不依赖字符数）；光标压在某个字符上时（宽字符可能跨过 `col`）
  不再补空格，否则光标块会被推到宽字符之后。默认反显样式为
  `\x1b[7m ... \x1b[0m`。未聚焦或由硬件光标指示时原样返回，无需切分。

### `editor-visual-cursor` 折行换算

- `wrap-text` 会去掉段尾空格：未折行时直接计算原始前缀宽度，已折行时把
  最后一段之后的行尾空格补回，避免光标位于空格之后时显示列少算。
- 宽度已是布局宽度（内容最多占 0..width-1）：行尾光标 `raw-col = width`
  恰好落在预留列（组件最后一列），合法保留；仅 `raw-col` 超过预留列
  （尾部空格补回/宽字符越界）时夹到预留列。光标后有内容时仍由下方换行
  惩罚分支移至下一行行首。

### `render-editor-lines` 参数

`lines`、`row`、`col`、`focused?`、`placeholder`、`width`、`cursor-style`。
未聚焦且为空时显示占位文本。`%count-trailing-spaces` 统计 str 前 end 个字符
中末尾连续 ASCII 空格的个数。
