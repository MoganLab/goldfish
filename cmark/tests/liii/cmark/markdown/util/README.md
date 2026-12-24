# (liii cmark markdown util) 模块函数分类索引

`(liii cmark markdown util)` 提供反向渲染的无副作用通用工具：行列表拼接、统一前缀、缩进与最长字符游程计算。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/util
```

## 模块职责与通用工具约定

md-stem 反向渲染的无副作用通用工具：行列表拼接、统一前缀与游程计算。
仅被 `(liii cmark markdown ...)` 内部模块使用，不对最终用户开放。

- `string-split-lines`：字面内容按 `\n` 拆成行列表，保留末尾空行：
  `"a"` → `("a")`，`"a\n"` → `("a" "")`，`"\n"` → `("" "")`，`""` → `()`。
  渲染代码块内容时末尾空行不能丢，否则字面量末尾 `\n` 会丢失。
- `md-stem-error`：反向转换统一的错误形式，所有非法 md-stem 输入都报 `md-stem-error`，
  消息中带上出问题的节点类型，方便定位。
- `join-lines`：用换行符连接行列表。`append-line-lists`：依序拼接多组行列表（不插空行，空组跳过）。
- `prefix-lines`：给每个逻辑行加前缀；空行只保留无尾随空格的前缀（合法引用结构）。
- `indent-lines`：给非空行左侧补 n 个空格；空行保持为空（纯空行不破坏容器续行）。
- `longest-char-run`：字符在字符串中的最长连续游程长度（选 code fence 定界符用）。
- `make-string-repeat`：生成 count 个字符组成的字符串；count 非正整数时报类型错误。
