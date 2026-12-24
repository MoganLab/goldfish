# (liii cmark markdown document) 模块函数分类索引

`(liii cmark markdown document)` 组织 md-stem 顶层块间距并连接行列表，输出多行 Markdown 文本。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/document
```

## 模块职责与顶层块间距

md-stem 反向渲染的文档层：组织顶层块间距并连接行列表。块间空行在本层统一处理，
块渲染器不再自行插入。仅被 `(liii cmark markdown)` 入口使用。

- `render-md-stem-document`：已校验的文档体（`(md-stem ...)` 的 `cdr`）→ 多行文本
  （无末尾换行）。顶层块之间以空行分隔；空文档返回空字符串。
- `interpose-empty-line`：在相邻块的行列表之间插入一个空行；空行列表的块跳过。
