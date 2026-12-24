# (liii cmark html-entities) 模块函数分类索引

`(liii cmark html-entities)` 提供 HTML5 命名字符实体查找函数 `named-entity-value`。

## 数据来源与表结构

WHATWG HTML 命名字符实体表（CommonMark 字符引用解码用）：

- 数据来源：<https://html.spec.whatwg.org/entities.json>
- 共 2125 个带分号命名实体，仅存码点；运行时由 `utf8-string` 还原。
- 本文件为机器生成数据，不手工维护。
- `*html-entities*` 中每项形如 `(名字 . (码点 ...))`，名字不含 `&` 和 `;`。
