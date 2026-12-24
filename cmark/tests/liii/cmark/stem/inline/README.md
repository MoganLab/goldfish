# (liii cmark stem inline) 模块函数分类索引

`(liii cmark stem inline)` 提供 md-stem 转换辅助函数。

## 图片 alt 转换规则

- `node->plain-text`：把节点渲染为纯文本（CommonMark §6.6：嵌套 link/em/image 取文本）。
- `collect-image-alt-items`（§3.11）：收集 image alt 的子节点片段，其中 math/emoji（项目扩展
  节点，`math-inline-stem`）保留语义结构，其余节点取纯文本；空 alt 由调用方输出 `""`。
