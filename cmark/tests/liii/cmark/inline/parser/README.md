# (liii cmark inline parser) 模块函数分类索引

`(liii cmark inline parser)` 定义内联解析状态记录与各行内元素解析函数。

## 查看函数文档

```bash
gf doc liii/cmark/inline/parser
```

## 行内解析约定

- `*bare-autolink-enabled*`：bare autolink 全局开关（Goldfish 扩展，非 CommonMark），默认开启。
- `parse-inline-text`：解析文本片段（§3.11）。
- code span 规范化（`normalize-code-span`）：换行转空格；两端各剥一个空格，但内容全为空格时
  不剥（Example 121/145/334，Example 334 内容全空格保留原样）。未闭合 code span 只消费起始
  反引号并继续解析后续，避免吞掉整个剩余串。
- `parse-em-or-strong` 遵循 CommonMark flanking 规则（§6.2，Example 352-398）：
  字符类别判定基于 UTF-8 解码后的码点（字节寻址下的多字节字符须解码，Example 394/406），
  UTF-8 解码返回 `(cons codepoint char-len)`（非法或越界返回 `#f`），行首/行尾计为空白。
- `\(` 是数学定界（数学扩展），判定须在 `backslash-char?` 转义分支之前；`\\(` 由转义分支
  先消费 `\\`，主循环不会停在被转义的 `\(` 上。
