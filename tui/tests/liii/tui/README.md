# (liii tui) 模块导览

`(liii tui)` 是 Goldfish Scheme 终端用户界面（TUI）的顶层聚合库，整合了组件模型、文本测量、终端抽象、屏幕驱动、容器布局、滚动视口、动画加载器、多行编辑器、鼠标交互、模糊匹配、下拉选择与系统剪贴板等核心模块。

使用时导入：

```scheme
(import (liii tui))
```

## 子模块导览

| 子模块 | 说明 |
|---|---|
| `(liii tui component)` | TUI 核心组件协议与基础文本/空白占位组件 |
| `(liii tui text-width)` | ANSI 控制序列过滤与视觉字符宽度计算 |
| `(liii tui terminal)` | 终端抽象层（标准终端、虚拟终端与 ANSI/VT 协议支持） |
| `(liii tui main-screen)` | 主屏双缓冲差异比对（Diff）与增量渲染驱动 |
| `(liii tui alt-screen)` | 备用屏（Alt Screen）独立全屏驱动 |
| `(liii tui box)` | 高级排版容器（边框 Box、VStack、HStack、动态 Container 与 MouseRegion） |
| `(liii tui scroll-view)` | 文本/组件滚动视口引擎 |
| `(liii tui loader)` | 转轮动画（Spinner）与状态指示组件 |
| `(liii tui editor)` | 单行/多行文本编辑框、撤销重做与粘贴处理 |
| `(liii tui mouse)` | 鼠标事件（按下/释放/拖拽/滚轮/点击）协议与解析 |
| `(liii tui fuzzy)` | 模糊搜索匹配与排序过滤 |
| `(liii tui select-list)` | 交互式单选列表组件 |
| `(liii tui clipboard)` | OSC 52 与系统原生剪贴板跨终端复制能力 |

## 查看函数文档

各导出函数的具体用法与测试用例参见各子模块目录下的测试文件。可通过如下命令查看指定函数文档：

```bash
gf doc <函数名>
```

## 源码注释规范

`tui/` 的源代码遵守 `no-comment` 规则（已从 `gf_check.json` 的 `no-comment`
豁免列表中移除）：禁止分号行注释、块注释 `#|...|#` 与 datum 注释 `#;`。
仅以下两类注释不受限制：

- 文件开头的连续许可证注释区（由项目模板维护，规则自动豁免，区内不得夹空行）。
- `gf fmt` 在多行列表闭合时生成的右括号行尾标记（如 `) ;define`、`) ;let`）。

模块定位、设计契约与边界行为统一维护在本导览与 `tui/tests/liii/tui/**/README.md`
的「设计说明」小节，不在源码中保留解释性注释。修改源码后运行：

```bash
bin/gf check --only no-comment tui/
bin/gf fmt --check tui/
```
