# (liii cmark inline autolink) 模块函数分类索引

`(liii cmark inline autolink)` 负责识别并解析尖括号自动链接（`<https://...>`）及裸链接（`https://...`）。

## 查看函数文档

```bash
gf doc liii/cmark/inline/autolink
```

## 实现约定

`ascii-alnum?` 复用 `(liii ascii)` 的 `ascii-alphanumeric?`。
