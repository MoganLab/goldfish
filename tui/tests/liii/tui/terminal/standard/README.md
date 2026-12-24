# (liii tui terminal standard) 模块函数索引

`(liii tui terminal standard)` 提供基于 ANSI 转义序列的标准（真实）终端实现，支持输出端口重定向、动态尺寸探测以及 inline 模式下的相对光标定位。

使用时导入：

```scheme
(import (liii tui terminal standard))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-standard-terminal
```

## 函数分类索引

### 标准终端创建与谓词
- `make-standard-terminal` - 创建标准终端实例
- `standard-terminal?` - 判断是否为标准终端实例

## 设计说明

### 光标 state 与 CR 前置

- 光标 state 在 `write` 推进物理光标后失效；清屏后光标回到原点且无待换行
  状态，state 重新可信。
- 采用 CR 优先的光标移动：写满整行（末列）后终端处于 autowrap 待换行
  状态，必须先用 `\r` 清除待定状态再做相对移动（对齐上游 `\r\n` 模式），
  否则 Windows conpty 会吞掉最后一列的字符（边框/页脚末字符消失）。CR
  前置先清待换行状态、归零列，再做垂直/水平相对移动；非 inline 绝对定位
  同样 CR 前置，写满末列后的待定单元格必须先被 CR 清除，否则 conpty 会
  丢弃该字符。
- 已在同位置且 state 未失效时不重发定位序列，避免无变化帧仍有输出
  （同步更新 state 在序列计算之后：先算序列再更新 state，`%st-inline-seq`
  依赖旧光标位置）。

### 清屏重置

清屏后全量重绘，曾经的最大行不再有效：重置 inline 追踪，否则退出 TUI
时 shell prompt 会落在残留区下方。
