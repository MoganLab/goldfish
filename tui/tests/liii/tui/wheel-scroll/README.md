# (liii tui wheel-scroll) 模块函数索引

`(liii tui wheel-scroll)` 提供鼠标滚轮滚动加速器实现，支持根据滚轮物理事件的时间间隔自动加速计算滚动行数（auto 模式），也支持配置固定单次滚动行数。

使用时导入：

```scheme
(import (liii tui wheel-scroll))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-wheel-scroll-accelerator
```

## 函数分类索引

### 滚轮加速器创建与谓词
- `make-wheel-scroll-accelerator` - 创建滚轮加速器实例
- `wheel-scroll-accelerator?` - 判断对象是否为滚轮加速器实例

### 滚动计算与重置
- `wheel-scroll-next!` - 接收滚轮事件并计算本次滚动行数
- `wheel-scroll-reset!` - 重置滚轮加速器的内部手势状态

### 行数模式配置
- `wheel-scroll-lines` - 获取当前滚轮滚动行数模式
- `wheel-scroll-set-lines!` - 设置滚轮滚动行数模式（'auto 或正整数）

## 设计说明

### 滚轮加速器语义（对齐上游 `wheel-scroll.ts`）

把滚轮事件换算成滚动行数：

- `"auto"` 模式下，单次滚轮（孤立事件）滚动 1 行；快速连续滚动时按事件
  间隔加速，最多 6 行（`%max-auto-lines`）。
- 固定模式（正整数）始终按该行数滚动。

终端差异（对齐上游 `terminalAcceleratesWheel`）：macOS 本地终端（未经过
SSH）的滚轮事件已被系统加速，每个事件只代表 1 行，因此不再做二次加速。

### 内部常量

- `%burst-gap-ms`：同一物理滚轮刻度内的突发事件间隔（约 4ms 一次）。
- `%gesture-gap-ms`：超过该间隔视为一次新的滚动手势。
- `%reference-gap-ms`：参考间隔，事件间隔等于该值时每次事件滚动 1 行。
- `%max-auto-lines`：自动加速下的单次最大滚动行数。
- `%initial-time`：初始时间戳，保证第一次事件被判定为新手势。
- `%valid-lines?`：合法的滚动行数模式为 `'auto` 或正整数。

### `wheel-scroll-next!` 参数与分支

`direction`：-1 向上，1 向下；`now-ms`：事件发生时刻（毫秒）。返回本次滚轮
事件应滚动的行数（正整数）。新手势重置平均间隔与进位、滚动 1 行；同一
物理刻度的突发事件不加速。
