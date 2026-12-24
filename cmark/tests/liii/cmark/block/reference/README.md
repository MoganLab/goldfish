# (liii cmark block reference) 模块函数分类索引

`(liii cmark block reference)` 负责链接引用定义映射表及定义解析。

## 引用定义解析契约

- `unicode-case-fold`：空白折叠 + Unicode case folding（Example 206/540）。Goldfish 的
  `string-downcase` 是简单 1:1 映射，`ß`（UTF-8 2 字节）/ `ẞ`（UTF-8 3 字节）需显式折叠为 `ss`。
- label 规范化：项目扩展会在 label 规范化前解码 entity（使 `[my&amp;ref]` 匹配 `my&ref`）；
  但**不**解码 backslash escape——Example 545/549/550 要求转义按字面匹配，保留反斜杠。
- label 合法性：label 内未转义 `[` 使定义非法（Example 546 `[ref[]: /uri`）；
  规范化后 label 至少含一个非空白字符（Example 551/552）。跨行空白由 `skip-ws-across` 跳过。
- `decode-backslash-escapes-in-string` 复用 `(liii cmark inline escape)` 的公共实现。
- `parse-link-destination`：按首字符区分 `<...>` 角括号或裸解析（§3.14）；
  `finish-reference` 组装 label+url+title 起止（§3.14）。
