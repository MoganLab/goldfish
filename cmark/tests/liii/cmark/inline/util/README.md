# (liii cmark inline util) 模块函数分类索引

`(liii cmark inline util)` 提供行内扫描与边界判定辅助工具。

## 查看函数文档

```bash
gf doc liii/cmark/inline/util
```

## 裸链接候选扫描规则与性能优化

- `email-local-char?`：email local 部分字符集合 = ascii 字母数字 + CommonMark email local
  标点（不含 `@`）。`email-cont-char?` 为 email/URL candidate 连续字符集合 = email local + `@`。
- 性能优化（issue 1032）：`find-next-special` 若对连续 email-candidate 字符的每个位置都调用
  `bare-autolink-start?`（内部 `find-bare-email-end` 全段扫描）代价高。email/URL 自动链接的
  必要条件是相应区间内含 `@`（构成 email）或 `h`（构成 `http://` URL）：若一段连续
  email-candidate 字符既不含 `@` 也不含 `h`，区间内每个位置均判 false，可整体跳过。
  `find-next-special-else-bound` 返回下一个需重新判断的边界位置：
  - 固定特殊字符 / 非 email-candidate 字符 / `h` 起始的 URL → 返回该位置；
  - email 起始的 `@` → 返回其前连续 email-local 段起点（若在 `i` 之后），否则跳过一个字符。
