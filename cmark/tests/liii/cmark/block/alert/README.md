# (liii cmark block alert) 模块函数分类索引

`(liii cmark block alert)` 负责 GitHub/Goldfish Alert 块（`> [!NOTE]` 等）的识别与收集。

## 设计说明

`alert-tail-ok?` 检查 alert 尾部：结束标记后必须是行尾或空白（§3.14 alert 语法）。
