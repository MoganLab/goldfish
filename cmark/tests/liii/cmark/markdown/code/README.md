# (liii cmark markdown code) 模块函数分类索引

`(liii cmark markdown code)` 为行内代码和围栏代码块计算安全定界符、填充与 fence 长度。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/code
```

## 模块职责与定界计算规则

md-stem 反向渲染的代码定界计算：为行内代码选择安全长度的反引号定界符与必要填充，
为围栏代码块计算 fence。只做纯计算，不做拼接。仅被 `(liii cmark markdown ...)` 内部模块使用。

- `code-span-delimiter`：反引号游程长度 = `max(1, 内容最长反引号游程 + 1)`；
  常见内容（无反引号）得到单个反引号。
- `code-span-content`：两种情况需要在内容两侧各补一个空格：
  1. 内容首或尾是空格（否则会被解析器剥掉）；
  2. 内容首或尾是反引号（否则会与定界符合并成更长游程，导致闭合游程长度不匹配，
     如 `X```x```X` 会解析为 `(code "x")`）。
- `code-fence-length`：围栏长度 = `max(3, 内容最长反引号游程 + 1)`。使用反引号围栏；
  info 字符串由调用方拼接并保证不含反引号。
