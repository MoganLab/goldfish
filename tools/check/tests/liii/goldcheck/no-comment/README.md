# (liii goldcheck no-comment) 模块函数分类索引

源代码注释检查：禁止分号行注释、块注释 `#|...|#` 与 datum 注释 `#;`。
文件开头连续注释区豁免，且该连续区内部不得夹带空行——空行同样占用
`max-file-lines` 行数配额，应直接提示删除以保持头部注释连续。本规则
只检查源代码，跳过单元测试及 `tests/` 下的夹具文件。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、注释检查
- `check-no-comment` - 检查源文件是否出现注释，并维护头部连续注释区豁免与注释间空行违规
- `source-file?` - 判断文件是否为应执行 no-comment 检查的源代码文件

## 扫描状态机

`check-no-comment` 按字符逐个扫描整篇源码，词法识别注释、字符串、字符字面量
与括号结构，维护头部连续注释区豁免。状态字段：

- `header?`：是否仍处于头部豁免区
- `header-saw?`：头部是否已经出现过注释
- `pending-blanks`：头部空行缓冲，遇到后续注释时回填为夹带空行违规
- `line-start?`：是否处于行首（用于判定空行）

命中行注释时：处于头部则登记并清空空行缓冲；否则判断是否为 `gf fmt` 闭合
标记，非标记者记为 `line-comment`。命中块注释时同理，记为 `block-comment`。
命中 datum 注释 `#;` 时记为 `datum-comment`，并跳过其后的整个 datum。

### `gf fmt` 闭合标记豁免

`gf fmt` 在多行列表闭合时输出形如 `<缩进>) ;tag-name` 的行，其中 tag-name
是 opener 关键字（如 `define`/`let`/`if`/`begin`）或空字符串。这类标记由
格式化器自动维护，不属本规则禁止的解释性注释，故予以豁免。判据：从分号向前
回溯，跳过空白后必须紧邻 `)`，且继续向前到行首只允许 `)` 与空白；从分号向后
到行尾，只允许 Scheme 标识符字符（不含空白）或为空。

### 词法跳过辅助

字符串、字符字面量、原始字符串 `#"..."` 与 `|...|` 符号中的注释标记不误报，
由 `(liii goldcheck no-comment internal scan)` 与 `(liii goldcheck no-comment
internal raw)` 提供。datum 注释内部的嵌套块注释与 datum 由 scan 子模块吸收，
不交回主状态机分派。原始字符串跳过辅助拆分为独立模块 `internal/raw`，以降低
`internal/scan` 的语法树嵌套深度。

## 子模块文档

- `(liii goldcheck no-comment internal scan)` - 词法跳过辅助，状态为 `(cons i line)`
- `(liii goldcheck no-comment internal raw)` - 原始字符串 `#"..."` 跳过辅助
