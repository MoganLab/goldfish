# (liii tui keys parser) 模块函数索引

`(liii tui keys parser)` 提供终端按键输入的解析函数，将按键
字节流解析为按键名，支持 ASCII 字符、UTF-8 多字节字符、控制
字符以及包括 kitty CSI-u / xterm modifyOtherKeys 增强键盘协议
在内的转义序列。按键码表查询由 `(liii tui keys table)` 提供。

使用时导入：

```scheme
(import (liii tui keys parser))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc parse-key
```

## 函数分类索引

### 按键解析
- `parse-key` - 解析单次按键输入，返回按键名
- `parse-keys` - 解析连续按键流，返回按键名列表

## 设计说明

### kitty CSI-u / xterm modifyOtherKeys 合成

`%combine-csi-u-key` 合成增强键盘协议的按键：

- code 是未修饰键的 Unicode codepoint（可打印键 32..126）；mod-code 与
  `%modifier-prefix` 同表（3=alt、5=ctrl、6=shift+ctrl ...）。
- 无修饰或仅 shift 的可打印键不合成（可打印键的 shift 由终端直接上报字符
  本身）；code 或修饰码超出范围的维持 `'escape` 回落，不建功能键全量码表。
- 可打印 code 到键名的映射：空格的键名是 `space`，其余可打印键直接用字符
  本身（`%printable-key-name`）。

### SGR 鼠标序列分流

`%try-parse-mouse`：参数段以 `<` 开头的是 SGR 鼠标序列（1006 模式），拼回
完整序列（参数段 + 终结字节 M/m）交给 `(liii tui mouse)` 解析；非鼠标则回退
到普通 CSI 键解析。

### ESC ESC Meta 前缀

`%parse-meta-escape` 处理 macOS 终端 Option=Meta/Esc+ 时 Option+键的编码
形式：消费第二个 ESC，解析剩余序列合成 alt- 组合键（`ESC ESC [A → alt-up`）；
双 ESC 之后无字节或非 CSI/SS3 起始时维持双击 escape 现状。
