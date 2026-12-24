# (liii goldfmt stem-fmt) 模块函数分类索引

TeXmacs stem 语言处理器：`(liii goldfmt stem-fmt)`。

`.stem` 文件是 TeXmacs 宏包的源格式，其中的 `quote`/`quasiquote`/`unquote`/`unquote-splicing` 是普通符号而非 Scheme reader 语法，格式化时必须保持原样，不能糖化为 `'` `` ` `` `,` `,@`（TeXmacs 无法识别这些写法，改写会损坏文件）。格式化核心复用 `(liii goldfmt stem)`，通过 `format-stem-string` 格式化（结构原样约定：源码中的 `'x` / `,x` 统一输出为 `(quote x)` / `(unquote x)`）。加载时通过 `register-lang!` 把自己注册进 `(liii goldfmt lang)`。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `stem-extensions`
- `stem-format-file-quiet`
- `stem-fmt-one`
- `stem-check-file-quiet`
- `stem-check-one`
- `stem-check-files`
