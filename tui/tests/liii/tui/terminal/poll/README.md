# (liii tui terminal poll) 模块函数索引

`(liii tui terminal poll)` 提供终端输入轮询与按键解析能力，包括非阻塞按键读取、ANSI 转义字节流解析、UTF-8 字节解码、鼠标 click 事件合成以及 bracketed paste 粘贴模式开关。

使用时导入：

```scheme
(import (liii tui terminal poll))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc terminal-poll-key
```

## 函数分类索引

### 按键轮询与粘贴模式
- `terminal-poll-key` - 非阻塞读取一个按键或鼠标事件
- `terminal-paste-mode?` - 查询粘贴模式开关状态
- `terminal-set-paste-mode!` - 开启或关闭粘贴模式
- `terminal-drain-mouse-events` - 一次性取走所有已到达的鼠标事件

### 字节流解析
- `%poll-console-key` - 从当前控制台非阻塞读取按键
- `%resolve-ansi-bytes` - 解析 ANSI 转义字节流
- `%resolve-utf8-bytes` - 解码 UTF-8 字节序列

### 鼠标事件合成
- `%poll-mouse-feed` - 注入字节流驱动 click 合成
- `%poll-mouse-reset!` - 清空 click 合成的 press 状态

## 设计说明

### bracketed paste

终端把整段粘贴包在 `ESC[200~ ... ESC[201~` 之间；Windows 控制台不走该
协议，因此另有“输入突发”兜底：首字符之后若队列里立刻还有输入，视为一次
粘贴突发。`rev-bytes` 以最新字节在前；`expect` 同样最新在前。

### 转义序列完整性判定

`%resolve-ansi-bytes` 判定转义序列是否已完整（bytes 按到达顺序排列）：

- `ESC ESC [ ... <终结字节>` → 双 ESC Meta 序列（macOS Option=Esc+）
- `ESC ESC O <键>` → 双 ESC Meta 的 SS3 形式
- `ESC [ ... <终结字节>` → CSI 序列（鼠标 SGR 事件即此类）
- `ESC O <终结字节>` → SS3 序列
- `ESC <字符>` → 单字符转义

序列完整即可停止读取：否则每个转义序列都要在末尾多等一次超时（鼠标滚轮
事件因此凭空多出 10ms 延迟）。双 ESC Meta 前缀（如 Option+方向键）不提前
判完整：序列字节聚齐后一次返回完整序列，真双击 ESC 则由超时兜底，解析为
escape，行为不变。读取一个转义序列的字节按到达顺序累积，序列完整即返回
`ESC[200~` 之后的字节，读到 `ESC[201~` 或超时为止。

### click 合成

press 与同位置同按钮 release 合成 click（对齐上游 pi 的合成机制），其他
事件透传并按需更新 press 状态。事件到达时刻在读取到完整序列时打戳，供
滚轮加速按真实间隔换算。`%poll-mouse-feed` / `%poll-mouse-reset!` 为测试
接缝，直接注入字节流驱动 click 合成；reset 清空 press 状态。

### UTF-8 读取

读取一个 UTF-8 多字节字符：首字节已读入，还需读取后续的 total-len-1 个
连续字节。

### 回填与排空

- `terminal-poll-key` 等把一个按键原样放回输入队列头部（不丢键、不改顺序）：
  标准终端走 `%pending-keys` 栈（只回填一个键，出栈即恢复原序），虚拟终端
  走 unshift（插回队首）。
- `terminal-drain-mouse-events` 一次性取走当前已到达的所有鼠标事件
  （非阻塞）。遇到非鼠标按键立即停止，并把它原样放回输入队列头部：既不
  丢按键，也不改变按键顺序。典型用法：滚轮事件连续到达时一次取走、合并
  成一次滚动，避免单事件渲染耗时大于事件到达间隔时输入不断积压
  （越滚越慢）。
