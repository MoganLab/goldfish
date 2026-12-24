# (liii tui clipboard native) 模块函数索引

`(liii tui clipboard native)` 提供底层跨平台原生系统剪贴板工具调用支持，按操作系统调用系统剪贴板命令（Windows 的 clip，macOS 的 pbcopy，Linux 的 wl-copy/wl-paste/xclip/xsel）。

使用时导入：

```scheme
(import (liii tui clipboard native))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc native-clipboard-copy!
```

## 函数分类索引

### 原生剪贴板
- `native-clipboard-copy!` - 调用操作系统原生剪贴板工具写入文本
- `native-clipboard-text` - 跨平台读取外部剪贴板文本
- `native-clipboard-image-path` - 跨平台从外部系统剪贴板读取图片并保存为临时路径

## 设计说明

- 读取与写入均提供测试可注入 runner：参数为 argv 列表（读取）或 argv 列表
  与待复制文本（写入），返回文本或 `#f` / 布尔值。
- 读取按当前图形环境选择命令，不依赖桌面工具是否存在。
- 写入的生产执行器通过标准输入发送文本，避免 shell 转义及参数长度限制。
