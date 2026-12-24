# (liii tui text-width wrap) 模块函数索引

`(liii tui text-width wrap)` 提供按终端视觉显示宽度对文本进行安全折行的功能，支持保留换行、按单词折行（word wrap）、CJK 双宽字符安全换行以及 ANSI 转义序列样式保持。

使用时导入：

```scheme
(import (liii tui text-width wrap))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc wrap-text
```

## 函数分类索引

### 文本折行
- `wrap-text` - 按终端视觉显示宽度对文本进行安全折行，返回行字符串列表

## 设计说明

- 收尾去掉行尾空格后追加选择性复位（不再发 `\x1b[0m` 全重置）。
- 裸 ESC（非 CSI/OSC 开头，如不完整 OSC 的残余）零宽丢弃，避免
  `%scan-ascii-word` 返回空词不前进导致死循环。
- 逗号作为独立 token，使逗号分隔的长列表可在条目边界折行。
- 非法 UTF-8 字节替换为 U+FFFD：宽度计算与折行输出都基于合法文本，与渲染
  管线的清理行为一致（合法输入返回原串对象，无额外分配）。
