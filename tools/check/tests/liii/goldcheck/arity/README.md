# (liii goldcheck arity) 测试索引

覆盖同文件过程调用的实参数量检查、保守跳过条件及警告报告行为。

- `check-arity-test.scm` - 测试 `check-arity`

## 赋值抑制分析（内部模块）

`(liii goldcheck arity internal mutation)` 收集在当前表达式之外可见的赋值目标：
遇到无法识别的语法形式时保守保留潜在赋值，而非盲目信任旧的参数签名。
`lambda` / `define*` 的默认参数表达式本身可以引用外层绑定，其中的赋值同样计入。
