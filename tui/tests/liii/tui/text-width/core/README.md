# (liii tui text-width core) 模块函数索引

`(liii tui text-width core)` 提供终端视觉列宽计算与 ANSI 转义序列处理的核心底层函数，支持 ASCII、CJK 全角字符、Emoji 与零宽字符的宽度计算，以及 ANSI CSI/OSC 序列匹配与剥除。

使用时导入：

```scheme
(import (liii tui text-width core))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc display-width
```

## 函数分类索引

### 视觉宽度计算
- `display-width` - 计算字符串在终端中的视觉显示列宽
- `display-width-prefix` - 计算字符串前 n 个字符占用的视觉列宽
- `%codepoint-width` - 计算单个 Unicode 码点在终端中的显示列宽

### ANSI 转义序列处理
- `strip-ansi` - 剔除字符串中的 ANSI 转义序列
- `%match-ansi` - 匹配 ANSI 转义序列（CSI、OSC、字符串序列及短 ESC 序列）
- `%match-ansi-csi` - 匹配 ANSI CSI 转义序列
- `%match-ansi-osc` - 匹配 ANSI OSC 转义序列
- `%is-sgr-reset?` - 判断字符串是否为 ANSI SGR 重置序列

`strip-ansi` 同时支持 RIS（`ESC c`）、键盘模式等短 ESC 序列，以及带私有参数的
SGR 鼠标报告。不完整 CSI/OSC 保留给后续流式输入补全。

## 设计说明

### 短 ESC 序列

ESC 引导的双字节序列覆盖 ECMA-48 的 Fe/Fs/Fp/nF 终结字节：包括
RIS（`ESC c`）、保存/恢复光标（`ESC 7/8`）、键盘模式（`ESC =/>`）及字符串
终结符（`ESC \`）。终结字节本身也必须消费，不能只删除 ESC。普通字母
（如 `ESC b`）不是合法 Fe 序列，不能误吞后续文本。`[ ] P ^ _ X` 是 CSI 或
字符串序列的引导符，由前面的专用匹配器处理；不完整时不能当作独立
短 ESC 序列。

### OSC 与 C1

- DCS/SOS/PM/APC 字符串序列与 OSC 一样等待 BEL、`ESC \` 或 C1 ST。
- OSC 序列 `ESC ] ... ST`，ST ∈ { BEL(0x07)，ESC(27 92)，C1 ST(0x9C) }，
  对齐上游 ansi-regex：OSC 到第一个终结符为止。无终结符（不完整 OSC）
  返回 `#f`，保守不剥，等待流式后续块补全。
- 单字节 C1 CSI（U+009B，UTF-8 `C2 9B`）。

### `%match-ansi`

返回任意 ANSI 转义序列（CSI、OSC 或短 ESC 序列）的结束位置，均不匹配时
返回 `#f`。CSI/OSC 优先于短 ESC，保证其载荷不被逐字节输出。不含 ESC
字节时无转义序列可剥，直接返回原串（对齐上游 ansi-regex 的
`includes("\u001B")` 检查，避免渲染层每帧对纯文本输出做逐字节重建的
浪费）。

### `strip-ansi` 与非法 UTF-8

剔除 ANSI 转义序列的同时把非法 UTF-8 字节替换为 U+FFFD，避免
`utf8->string` 对非法字节抛 value-error（子进程输出可能含被截断的多字节
序列或二进制垃圾）。单遍扫描：ANSI 序列按段剥除，段间文本整段做一次
`utf8-replace-invalid`；非法 UTF-8 字节对替换为 U+FFFD 后的串重算宽度，
与清理后文本的实际渲染宽度一致（U+FFFD 宽 1），替换结果为严格合法 UTF-8，
重入后不会再触发该分支。

### `display-width-prefix`

`display-width-prefix` 返回前 n 个 Unicode 字符占用的终端列宽：n 是字符
（码点）个数，不是字节数；宽度规则与 `display-width` 完全一致。非法
UTF-8 字节对替换为 U+FFFD 后的串重算（同 `display-width`）。
