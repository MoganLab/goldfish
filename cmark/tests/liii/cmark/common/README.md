# (liii cmark common) 模块函数分类索引

`(liii cmark common)` 提供 cmark 内部共享的 URI 编码、节点数据访问与 HTML 标签判断辅助工具。

## 模块定位与公共契约

cmark 公共工具，被多个行内模块共享，避免相互 import 循环。

- `node-data-ref`：cmark 节点 data alist 取 key 带默认值（三份统一版）。
- `decode-title-escapes`：title 解码反斜杠转义与字符引用（统一 `decode-link-title` /
  `decode-title-escapes`）。
- `percent-encode-uri`：URL 百分号编码，保留 RFC 3986 unreserved + reserved 字符集，其余字节
  编码为 `%XX`（CommonMark Example 20/32/33/195/202/206）。可选 `extra-encode-chars` 参数
  强制额外编码字符（如 autolink 场景 CommonMark 要求编码 `[` `]`）。
- HTML 公共工具（inline/block 共享）：`html-tag-name-char?` 为字母/数字/连字符；
  `read-html-tag-name` 从 `start` 读 HTML 标签名（须以字母开头），返回名字结束位置或 `#f`。
