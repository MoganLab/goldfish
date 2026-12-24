# (liii tui terminal key-map) 模块函数索引

`(liii tui terminal key-map)` 提供终端控制台按键码到按键符号的映射表，覆盖标准控制字符、方向与导航键、Ctrl/Alt 组合键以及 F1-F12 功能键。

使用时导入：

```scheme
(import (liii tui terminal key-map))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc %map-standard-key
```

## 函数分类索引

### 按键码映射
- `%map-standard-key` - 映射标准控制台字节码为按键
- `%map-extended-key` - 映射控制台扩展键码为按键

## 设计说明

- Alt 扩展键码（任务 1197）沿用 DOS 101 键扩展码表的 Alt 行，与上方 Ctrl 行
  （115/116/117/141/145/147）同一张码表；由 `src/liii_os.cpp` 的
  `KEY_EVENT` 分支在 Alt 按下时编码，供 Windows 控制台路径保留 Alt 修饰位
  （如 Alt+Up 撤回排队消息）。Ctrl+Alt 组合沿用 Ctrl 码，由
  `%poll-console-key` 依修饰状态另行处理。
- 裸字节 15 是真正的 Ctrl+O（pty/Windows 控制台层均如此）；Shift+Tab 由
  C++ 控制台层编码为 353（curses `KEY_BTAB`），DOS conio 的 15 扩展码仅
  出现在 0/224 前缀之后（`%map-extended-key`）。
