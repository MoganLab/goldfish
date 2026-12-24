# (liii tui scroll-view) 模块函数索引

`(liii tui scroll-view)` 提供在终端全屏表面承载可滚动内容的视口容器，支持内容自动跟随（follow 模式）、相对滚动、翻页、直达顶底以及缓存复用机制。

使用时导入：

```scheme
(import (liii tui scroll-view))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-scroll-view
```

## 函数分类索引

### 视口容器创建与谓词
- `make-scroll-view` - 创建滚动视口实例
- `scroll-view?` - 判断是否为滚动视口实例

### 内容管理与缓存
- `scroll-view-content` - 获取视口内容组件
- `scroll-view-set-content!` - 设置新的内容组件
- `scroll-view-invalidate!` - 清除内部内容行缓存

### 视口状态与位置
- `scroll-view-offset` - 获取当前行偏移量
- `scroll-view-set-offset!` - 显式设置行偏移量
- `scroll-view-follow?` - 判断是否处于内容跟随模式
- `scroll-view-set-follow!` - 开启或关闭跟随模式
- `scroll-view-total-lines` - 获取内容总行数
- `scroll-view-max-offset` - 获取最大有效偏移量
- `scroll-view-height` - 获取视口最近记录高度

### 滚动控制与渲染
- `scroll-view-render-lines` - 渲染视口可见行
- `scroll-view-scroll-by!` - 相对行数滚动
- `scroll-view-page-up!` - 向上翻页
- `scroll-view-page-down!` - 向下翻页
- `scroll-view-to-top!` - 滚动到最顶部
- `scroll-view-to-bottom!` - 滚动到最底部

## 设计说明

### 视口语义（对齐上游 `scroll-view.ts`）

滚动视口在全屏场景下承载可滚动内容（如对话记录）：

- follow 模式下视口始终贴着内容末尾，新内容到达时自动跟随。
- 用户主动滚动后退出 follow，滚动位置保持不变。
- 滚动到末尾时重新进入 follow。

### 渲染缓存

- 内容行是组件渲染结果，需拆分内嵌换行以保证一行即一个终端行。拆分要逐行
  逐字符扫描换行，成本较高。
- 卡片类组件自带渲染缓存：内容未变时渲染出的是同一批行对象，因此缓存
  上一帧的渲染结果与拆分结果，并用行的对象标识（`eq?` 指针比较）判定
  内容是否变化：未变化直接复用拆分结果（零扫描、零分配）；变化时
  重新逐行扫描拆分（仅在内容真正变化时发生）。内容变化后行数缓存同时
  失效，避免上报过期的总行数。
- `scroll-view-invalidate!` 为显式失效缓存：内容组件内部变化（而非替换
  组件）时调用，令下一次取内容重新渲染与统计行数。

### 行数与偏移换算

- `scroll-view-total-lines` 优先使用上一帧渲染时缓存的行数，缓存失效
  （内容替换/显式 invalidate）时重新统计。
- `scroll-view-max-offset` 为内容总行数减去视口高度，最小为 0。
- `scroll-view-height` 为最近一次渲染的视口高度（行），供鼠标命中判断
  是否落在视口内。

### 渲染与滚动

- `scroll-view-render-lines` 渲染视口内的可见行；follow 模式下自动贴底。
  渲染时缓存内容总行数，供滚动换算上界。始终同步偏移量：follow 模式下
  也要记录实际贴底位置，否则后续翻页会相对过期的偏移量计算。
- `scroll-view-scroll-by!` 相对滚动 delta 行：正数向下，负数向上；滚动到
  末尾时恢复 follow。
