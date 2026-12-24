# (liii cmark inline html) 模块函数分类索引

`(liii cmark inline html)` 负责识别与定位行内原生 HTML 标签、注释与声明。

## 设计说明

`find-unquoted-tag-end` 是宽松标签结束扫描（declaration `<!...>` 用：跳过引号找 `>`）。
