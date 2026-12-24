# (liii cmark markdown containers) 模块函数分类索引

`(liii cmark markdown containers)` 渲染引用、Alert、有序/无序列表与任务项的容器标记、空行和缩进。

## 查看函数文档

```bash
gf doc liii/cmark/markdown/containers
```

## 模块职责与容器渲染规则

md-stem 反向渲染的容器层：渲染引用、Alert、有序/无序列表、任务项。只负责容器标记、
空行、缩进和递归子块；通过 `render-blocks` 回调递归，不反向导入 `blocks`，消除容器与
块级调度之间的循环依赖。仅被 `(liii cmark markdown blocks)` 使用。

- `render-container`：容器节点 → 行列表。容器的每一层只负责自身前缀和空行，
  不产生额外尾随空行。
- 引用块：`>` 行前缀；子块之间以空行分隔（空行也带 `>` 前缀保持引用结构）；
  空引用块渲染为单行 `>`（保持结构，重新解析仍为 `(blockquote)`）。
- Alert：`> [!KIND]` 首行 + 引用体；`interpose-blocks` 负责在子块间插入空行。
- 列表：
  - 无序列表 `(bullet-list tight/loose item ...)`；有序列表
    `(ordered-list start delimiter tight/loose item ...)`，编号从 `start` 起逐项递增。
  - 列表项 marker 如 `- ` / `1. `，后续行按 marker 宽度缩进。
  - 各项之间：loose 插入空行，tight 直接续接。列表项内多个块：tight 无空行
    （纯换行续接），loose 块间空行。
