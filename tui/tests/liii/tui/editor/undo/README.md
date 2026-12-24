# (liii tui editor undo) 模块函数索引

`(liii tui editor undo)` 提供行编辑器的撤销机制，支持状态快照捕获、连续打字合并单元与单步回滚。

使用时导入：

```scheme
(import (liii tui editor undo))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc %editor-snapshot
```

## 函数分类索引

### 撤销操作原语
- `%editor-snapshot` - 捕获当前状态快照
- `%editor-undo-type!` - 打字输入合并记录
- `%editor-undo!` - 执行单步撤销
- `%editor-undo-clear!` - 清空撤销历史

## 设计说明

### 撤销快照（对齐上游 `tui.editor.undo`）

快照为编辑前状态 `(lines row col pastes-snapshot)`：lines 与 pastes 注册表
内容均为不可变 list，各编辑操作一律重建新 list，快照持引用即等价深拷贝。

### fish 式合并

打字输入的快照记录按 fish 式合并：连续非空白字符共享同一快照（合并为
一个撤销单元），空白自成单元；空白输入前先记快照，使撤销时空格与随后的
词一起被移除。`%all-whitespace?` 判断是否全空白（含空串，视为需单独
成单元）。

### 操作语义

- `%editor-undo!`（Ctrl+Z）：弹出最近快照并恢复，栈空时不改变内容；
  恢复后触发 on-change。
- `%editor-undo-clear!`：清空撤销栈（提交后新一轮输入从零开始，对齐上游
  `submitValue`）。
