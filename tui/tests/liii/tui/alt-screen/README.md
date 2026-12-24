# (liii tui alt-screen) 模块函数索引

`(liii tui alt-screen)` 提供全屏终端表面的整帧渲染驱动，支持行差分增量重绘、终端同步刷新（sync block）、光标定位与全量重绘机制。

使用时导入：

```scheme
(import (liii tui alt-screen))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-alt-screen
```

## 函数分类索引

### 备用屏创建与属性
- `make-alt-screen` - 创建备用屏驱动实例
- `alt-screen?` - 判断是否为备用屏驱动实例
- `alt-screen-terminal` - 获取底层关联终端
- `alt-screen-lines` - 获取当前帧文本行列表

### 渲染与重绘控制
- `alt-screen-render!` - 渲染文本帧并更新光标
- `alt-screen-normalize` - 归一化帧内容（按宽度裁剪、按高度补齐）
- `alt-screen-clear!` - 清除终端屏幕与帧缓存
- `alt-screen-invalidate!` - 使缓存失效以强制重绘
- `alt-screen-refresh!` - 全量重绘当前帧
- `alt-screen-resize-check!` - 检测终端缩放并使整屏缓存失效

## 设计说明

### 备用屏定位（与 `(liii tui main-screen)` 的区别）

alt-screen 是整帧渲染的终端表面：

- `main-screen` 面向 inline 场景，内容行数可以超过终端高度，由终端自身滚动。
- `alt-screen` 面向全屏场景，每帧固定为终端高度，行内容超出部分由调用方
  （滚动视口）裁剪，渲染时按绝对行号定位并只重绘变化的行。

### 帧与归一化

- `alt-screen-lines` 是最近一次渲染的整帧内容（已按终端高度补齐/裁剪）。
- `alt-screen-normalize` 对整帧规范化：按终端宽度裁剪每行，并补齐到终端
  高度。对外暴露归一化，供 `pi-app-render!` 缓存归一化帧，保证 Working
  动画轻量 tick 构造的新帧与 buffer 上帧同源（逐行 `eq?` 命中）。

### 渲染顺序与 autowrap 规避

- 光标定位与可见性切换必须纳入 sync 块（对齐上游 `tui-alt-screen.ts`
  `doRender` 的 BEGIN..END 顺序）：行更新会把物理光标推到行首，定位序列
  若落在 sync 块外，IME pre-edit（跟随硬件光标）会闪烁。
- 写入一行时先清行尾残留再写内容（对齐上游 `ESC[2K` 前置模式）：写满
  整行后终端处于 autowrap 待换行状态，其后紧跟清行序列会让 Windows conpty
  丢弃末列字符（边框/页脚末字符消失）。写入该行会把物理光标推到行尾，
  必须显式复位到请求位置（否则光标会停在被改写行的末尾，输入区光标定位
  失效）。

### 至多一行变化快速路径

`alt-screen-render!` 提供 `alt-screen-render-one-line?` 至多一行变化检测：
返回变化行号列表（按帧序），或 `#f` 表示不适用快速路径（行数不一致或
超过一行变化）。逐行先 `eq?`（共享对象），再 `string=?` 兜底。快速路径
仅归一化并输出该行，跳过全帧归一化与字符串 diff，避免每拍约 1.7ms 的
全帧扫描（Working 动画轻量 tick 等场景）；commit 归一化后的完整帧与
原路径一致，保证下次比较同源。全部行未变且光标位置未变时仅 commit
（保持 buffer 同步），无输出。

### 光标可见性与状态

- 硬件光标位置是否与请求位置一致、光标定位/可见性是否需要输出：
  位置变化、可见性翻转或行更新推过光标时才发序列（行更新会移动物理
  光标，state 随之失效）。
- 光标定位但保持隐藏（对齐上游 `tui-alt-screen.ts`：硬件光标仅用于 IME
  候选窗定位，输入区光标由软件反显方块绘制，视觉形状不随终端默认
  光标（Windows beam / Linux block）变化）。

### 终端缩放检测

`alt-screen-resize-check!` 对比终端当前尺寸与上一次检测时记录的尺寸。
变化时更新记录并使整屏缓存失效（resize 后终端已对旧内容做 reflow，
增量 diff 无法再保证屏幕干净，下一次渲染自动全量重绘），返回 `#t`；
无变化、首次记录或终端无法报告尺寸时返回 `#f`。首次检测仅记录基准
尺寸，不算变化（刚按当前尺寸渲染过）。空闲轮询循环每轮调用一次即可
跟随终端缩放（ioctl 开销可忽略）。`alt-screen-refresh!` 为全量重绘：
清屏后按当前帧内容重新渲染。
