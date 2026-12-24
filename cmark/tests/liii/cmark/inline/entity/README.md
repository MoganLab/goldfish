# (liii cmark inline entity) 模块函数分类索引

`(liii cmark inline entity)` 负责 HTML5 命名与数字字符实体的识别与解码。

## 字符引用解码约定

- `codepoint->char-string`：Goldfish 字符串为字节导向，`integer->char` 仅接受 0x00..0xFF；
  Unicode 码点须用 `(liii unicode)` 的 `utf8-string` 还原（Example 25-27/206）。
- `named-entity-value`：查完整 WHATWG 命名实体表（带分号形式，来自 `(liii cmark html-entities)`）。
  表中名字为 symbol，解析出的 name 为 string，故用 `string->symbol` 查表。
- `unicode-scalar->string`：合法标量值排除 surrogate（0xD800..0xDFFF）与 > 0x10FFFF；
  越界或 surrogate 返回 `#f`，由调用方按原文保留（Example 28 的 `&#87654321;`）。
