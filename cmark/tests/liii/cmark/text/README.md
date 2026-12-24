# (liii cmark text) 模块函数分类索引

`(liii cmark text)` 提供 cmark 解析器共用的字符串处理与排序辅助函数。

## 查看函数文档

```bash
gf doc liii/cmark/text
```

## 重导出契约与通用工具约定

- 直接 re-export `(liii string)` 的 `string-join`、`string-index`、`string-trim-left`、
  `string-trim-right`（无本地定义）。若 `(liii string)` 缺少任一导出名，本库加载即失败；
  改动 `(liii string)` 导出名时需同步此处。
- 适配 re-export：`string-prefix?` ← `string-starts?`（参数顺序相反）；`string-trim` ←
  `string-trim-both`（SRFI-13 的 `string-trim` 只去左边，本项目 `string-trim` 语义是去两边）。
- 空白处理全部基于 `ascii-whitespace?`（codepoint 9-13 与空格 32），NBSP / 全角空格均不修剪。
- `string-prefix-at?`：检查 `str` 在 `pos` 位置是否以 `prefix` 开头。
- `string-split-lines`：按行切分并丢弃末尾空行（不同于 SRFI-13 `string-split` 保留末尾空串，
  markdown 解析不需要末尾空串，故保留自定义实现）。
- `char-run-length`：从 `start` 起统计连续字符 `ch` 的长度（统一 `count-run` / `count-backticks`）。
- `skip-ascii-whitespace`：从 `start` 起跳过 `ascii-whitespace?` 字符（统一 `skip-spaces`）。
- `assoc-ref-default`：alist 取 key 带默认值（统一 `node-data-ref` / `markdown-block-data-ref`）。
- `count-leading-indent`：数前导空格与 tab（区别于 `count-leading-spaces` 只数空格）。
- `string-index-of`、`char-at?`、`string-at?`：子串查找、指定位置字符比较、前缀匹配（越界安全，失败返回 `#f`）。
- `prepend-rev`：返回 `reverse(l) ++ acc`（尾共享 `acc`，不拷贝 `acc`，仅 O(len l)），
  避免反复 `append` 深拷贝导致 O(n²)。
- `stable-sort`：稳定归并排序（O(n log n)），`lt` 为严格全序谓词。不用 `(srfi srfi-132)` 的
  `list-sort`，因为 Goldfish 该实现为弱排序，乱序输入会退化为 O(n²)。
- `restore-math-greek-herk`：还原数学容器内被 `utf8->herk` 转为 `<#3C6>`/`<#3D5>`/`<#3D6>` 的
  希腊字母实体为 TeXmacs 命名符号（`<varphi>`/`<phi>`/`<varpi>`），保持与 cmmi 数学字体字形一致。
