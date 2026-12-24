# (liii tui mouse) 模块函数索引

`(liii tui mouse)` 提供终端 SGR 模式鼠标事件的建模与解析，包括按键（按下/释放/单击/拖动）、滚轮方向、光标坐标（0-based）以及修饰键（Shift/Ctrl/Alt）状态的提取。

使用时导入：

```scheme
(import (liii tui mouse))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-mouse-event
```

## 函数分类索引

### 鼠标事件对象创建与谓词
- `make-mouse-event` - 构造鼠标事件对象
- `mouse-event?` - 判断是否为鼠标事件对象
- `mouse-event-click?` - 判断是否为单击事件

### 鼠标转义序列解析
- `parse-mouse-event` - 解析 SGR 鼠标 ANSI 序列
- `mouse-sequence?` - 检验是否为 SGR 鼠标 ANSI 序列

### 属性访问器
- `mouse-event-type` - 获取事件类型（'press, 'release, 'click, 'drag, 'wheel-up, 'wheel-down 等）
- `mouse-event-button` - 获取按钮名称（'left, 'middle, 'right, 'none 等）
- `mouse-event-x` - 获取 0-based 列坐标
- `mouse-event-y` - 获取 0-based 行坐标
- `mouse-event-shift?` - 是否按下 Shift 键
- `mouse-event-ctrl?` - 是否按下 Ctrl 键
- `mouse-event-alt?` - 是否按下 Alt 键
- `mouse-event-time` - 获取事件时间戳

## 设计说明

### SGR 鼠标事件解析（XTerm 1006 模式）

参考上游 pi 的 `tui-alt-screen.ts`：序列形如 `ESC[<B;X;YM`（按下）/ `m`
（释放），B 为按钮码：低 2 位 0/1/2=左/中/右，bit3(8)=Alt，bit4(4)=Shift，
bit5(16)=Ctrl，bit6(32)=motion（拖动），bit7(64)=滚轮。X/Y 为 1-based 屏幕
坐标。Windows 控制台层（`src/liii_os.cpp`）将 MOUSE_EVENT 合成为同样的
SGR 字节序列，因此 Scheme 侧只需这一条解析路径。

### 事件时间戳

`mouse-event-time` 为事件到达时刻（单调时钟毫秒），`#f` 表示未知。滚轮
加速器依赖真实到达间隔换算行数（对齐上游 `wheel-scroll.ts`），合并处理
连续事件时必须保留各事件自己的时间，而非统一使用处理时刻。

### 构造与解析细节

- `make-mouse-event` 可选参数依次为 shift? ctrl? alt? time，均可省略
  （time 缺省 `#f`）。
- 按钮码低 2 位映射为符号；35（无按钮 motion）归为 `none`。
- `mouse-event-type` 取事件类型：滚轮优先，其次释放、拖动、按下。
- `parse-mouse-event` 解析 `ESC[<B;X;YM` / `ESC[<B;X;Ym`，坐标转为 0-based；
  可选 now-ms 为事件到达时刻（单调时钟毫秒），由 poll 层在读取时提供。
- `mouse-sequence?` 判断字节串内容是否为完整 SGR 鼠标序列（用于 poll 层
  分流）；内部 B;X;Y 拆分为 `(list bstr xstr ystr)`，形态不符返回 `#f`。
- click 是 press 与同位置同按钮 release 的合成事件（由 poll 层产生），
  对齐上游 pi `tui-alt-screen.ts` 的 click 合成机制。
