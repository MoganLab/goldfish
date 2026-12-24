# (liii cmark markdown validate) 模块函数分类索引

`(liii cmark markdown validate)` 集中校验 md-stem 文档、块、行内、列表和表格节点的形状、必填字段与枚举值。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/validate
```

## 模块职责与输入契约

md-stem 反向转换的输入契约：校验文档头、块、行内、列表和表格节点的形状、必填字段、
枚举值及字符串参数，集中产生带节点类型的 `md-stem-error`。仅被 `(liii cmark markdown ...)`
内部模块使用，不对最终用户开放。

- 节点形状：md-stem 节点必须是 `(符号 . 内容)` 形式的非空列表；字段数量精确校验时，
  节点总长度（含类型符号）必须等于期望值（`%expect-exact-arity`）。行内内容项必须是
  纯字符串或合法行内节点。`check-string-field` 是公开的字符串字段断言，供渲染器在取字段前复用。
- 文档层：`check-md-stem-document` 要求文档必须是 `(md-stem 块 ...)`，头为 `md-stem` 且
  子节点全部是合法块。
- 列表与容器：
  - `(bullet-list tight/loose item ...)`（至少 2 元素）；
  - `(ordered-list start delimiter tight/loose item ...)`（至少 4 元素）；
  - `(item [checked|unchecked] 块 ...)`；
  - `(alert note|tip|important|warning|caution 块 ...)`（至少 2 元素）。
- 表格：`(table (align 对齐 ...) (thead (tr 单元格 ...)) (tbody (tr 单元格 ...) ...))`。
  `align`、`thead`（长度 2）、`tbody` 各自须为对应头符号开头的真列表。
- 行内节点：`(link url title 行内 ...)` / `(image url title alt ...)` 至少 3 元素；
  `(raw-inline 语言 内容)` 精确 3 元素。
