# (liii cmark markdown) 模块函数分类索引

`(liii cmark markdown)` 提供 md-stem S 表达式到 Markdown 文本的反向转换接口 `md-stem->markdown`。

## 查看函数文档

```bash
gf doc liii/cmark/markdown
```

## 模块职责与渲染约定

md-stem 到 Markdown 的反向转换入口：校验文档头、调用文档渲染器、统一换行和末尾换行。
节点分派细节在 `markdown/` 子模块中实现。

`md-stem->markdown` 把 `(md-stem 块 ...)` S 表达式渲染为 Markdown 文本字符串：
顶层块以空行分隔，输出统一使用 `\n` 并以单个换行结尾；非法输入报 `md-stem-error`。
