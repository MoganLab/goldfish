# (liii cmark block parser) 模块函数分类索引

`(liii cmark block parser)` 提供 Markdown 块级结构解析器及块级行判定、收集接口。

## 查看函数文档

```bash
gf doc liii/cmark/block/parser
```

## 设计说明

- `parse-indented-code-block`：缩进已在 `collect-indented-code-block-lines` 剥除（Example 107-118）。
- `decode-fence-info`：info 字符串解码实体与反斜杠转义（Example 24 的 `\+`、Example 34 的 `&ouml;`）；
  代码内容 verbatim 保留，不做解码。
