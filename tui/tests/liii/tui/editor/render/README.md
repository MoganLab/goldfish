# (liii tui editor render) 模块函数索引

`(liii tui editor render)` 提供编辑器组件的高级渲染过程，集成水平边框、视口滚动上下提示与多行格式化。

使用时导入：

```scheme
(import (liii tui editor render))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc editor-render
```

## 函数分类索引

### 编辑器渲染
- `editor-render` - 渲染编辑器组件为行列表

## 设计说明

无角纯水平线边框样式复用 box border 渲染机制。内容折行预留最后一列给光标
（对齐上游 `layoutWidth = width - 1`），避免写满最后一列触发真实终端
autowrap 待换行状态；视口同步传组件宽度，由 `%ed-visual-lines` 内部统一
转换。
