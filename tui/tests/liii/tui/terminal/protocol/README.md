# (liii tui terminal protocol) 模块函数索引

`(liii tui terminal protocol)` 定义终端抽象协议与基础协议实现，覆盖尺寸查询、文本写入、光标定位与显隐、清屏、同步输出块（sync block）、raw 模式切换、备用屏切换以及鼠标上报模式开关。

使用时导入：

```scheme
(import (liii tui terminal protocol))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-terminal-record
```

## 函数分类索引

### 终端记录构建与属性
- `make-terminal-record` - 创建终端协议记录实例
- `terminal?` - 判断是否为终端实例
- `terminal-type` - 获取终端类型标识
- `terminal-data` - 获取终端实例的私有数据
- `terminal-data-set!` - 设置终端实例的私有数据

### 尺寸与文本输出
- `terminal-size` - 查询终端尺寸
- `terminal-write` - 向终端写入文本
- `terminal-flush` - 刷新终端输出缓冲

### 光标控制
- `terminal-cursor` - 查询光标位置
- `terminal-set-cursor!` - 设置光标位置
- `terminal-cursor-visible?` - 查询光标可见性
- `terminal-hide-cursor!` - 隐藏光标
- `terminal-show-cursor!` - 显示光标
- `terminal-max-y` - 查询曾渲染到达的最大行索引

### 清屏与同步输出
- `terminal-clear` - 清空整个终端表面
- `terminal-clear-line` - 清空当前行
- `terminal-clear-line-to-end` - 清除光标到行尾
- `terminal-begin-sync!` - 开启终端同步输出
- `terminal-end-sync!` - 结束终端同步输出

### 终端模式切换
- `terminal-enter-raw-mode!` - 进入 raw 模式
- `terminal-exit-raw-mode!` - 退出 raw 模式
- `terminal-enter-alt-screen!` - 进入备用屏
- `terminal-exit-alt-screen!` - 退出备用屏
- `terminal-mouse-mode!` - 开启/关闭鼠标事件上报

## 设计说明

- `terminal-max-y` 为终端曾渲染到达的最大行索引（0-based）。用于在退出
  TUI 时把光标定位到整个块的下方，而不是停留在最后一次渲染时光标所在的
  行（如输入框行），导致 shell prompt 画错位置。未提供实现时回退为当前
  光标行。
- 进入备用屏（alt screen）切换到独立的全屏缓冲区，主屏内容被完整保留，
  退出备用屏后自动恢复，对齐上游 `tui-alt-screen.ts` 的
  `ENTER_ALT_SCREEN` / `EXIT_ALT_SCREEN`。
- `terminal-mouse-mode!` 开启/关闭终端鼠标事件报告（Xterm 模式）：
  1000=按键上报，1002=按钮拖动上报，1006=SGR 十进制坐标编码。关闭时
  逆序下发，与开启对称。Windows 控制台不走 ANSI 鼠标，序列无副作用，
  实际事件由 C++ 层（`src/liii_os.cpp`）合成 SGR 字节流。
