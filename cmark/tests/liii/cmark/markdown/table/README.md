# (liii cmark markdown table) 模块函数分类索引

`(liii cmark markdown table)` 渲染表头、表体、对齐行与单元格，处理管道符及单元格内换行；按终端显示宽度计算逐列宽度，使用空格美化对齐（中文等宽字符计两列）。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/table
```

## 模块职责与表格对齐规则

md-stem 反向渲染的表格层：渲染表头、表体、对齐行和单元格，处理管道符转义与单元格内
行内内容，并按终端显示宽度美化对齐。仅被 `(liii cmark markdown blocks)` 使用。

- `render-table`：所有行按各列最大终端显示宽度补齐空格；单元格内容和分隔线均包含在
  宽度计算中，每列至少保留三个连字符。
- `table-column-widths`：不能用 `string-length`（字节长度）直接量 UTF-8 中文宽度；
  使用 `string-terminal-width` 按码点处理（宽字符计两列，组合字符计零列）。
- `render-align-line`：按列宽拉伸 default → `---`，left → `:--`，center → `:-:`，right → `--:`。
- `render-row`：`| 单元格 | 单元格 |`，右侧补空格使管道符纵向对齐。
