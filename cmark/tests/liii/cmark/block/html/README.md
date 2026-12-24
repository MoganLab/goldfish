# (liii cmark block html) 模块函数分类索引

`(liii cmark block html)` 负责块级原生 HTML（类型 1~7）的识别与收集。

## 设计说明

- `read-tag-name` 是薄适配：标签名扫描在公共工具 `read-html-tag-name`，此处补规范化与
  `(tag . end)` 返回值。
- `tag-open?` 判定字符串以 `<` 开头且长度 > 1（HTML 标签候选）。
