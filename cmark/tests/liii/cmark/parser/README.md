# (liii cmark parser) 模块函数分类索引

`(liii cmark parser)` 聚合导出块级解析器与行内解析器的核心接口。

## 查看函数文档

```bash
gf doc liii/cmark/parser
```

## 门面导出范围

生产级门面：只 re-export 生产代码消费的 3 个解析入口（块级解析的围栏/缩进代码块、行内解析），
其余解析函数由测试直接 import 子模块（`block-parser` / `inline-parser`）。
