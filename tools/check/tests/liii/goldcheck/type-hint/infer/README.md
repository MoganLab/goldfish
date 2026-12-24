# (liii goldcheck type-hint infer) 模块函数分类索引

静态类型推导与类型实参匹配检查，用于在已知 hint 类型环境下遍历原库函数体，发现明确的实参与形参类型冲突。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、函数体调用类型推导
- `check-infer` - 针对指定 hint 库与其对应原库执行文件级调用实参类型检查
- `check-file-infer` - 按文件 import 依赖的 hint 检查任意 define-library 源码文件
- `walk-bodies` - 在类型环境下遍历函数体表达式列表，收集实参类型冲突

用原库 import 依赖的 hint 建立类型环境，检查函数体内过程调用的实参类型冲突。
字面量与调用返回值参与推导，无法确定的记 `unknown`，`unknown` 不报，只有确定的
类型冲突才报告。`let` 绑定列表推导局部类型绑定：`let*` 按顺序推导，普通 `let`
与命名 `let` 为并行语义。`when` 的 body 按 test 为真收窄；`unless` 常用作前置
校验（body 为 error/exit/return），其后的序列代码按 test 全部成立收窄。关键字
参数调用保守跳过实参类型检查，避免误报。`check-file-infer` 跳过本地 define
的名字（定义遮蔽导入），hint 库自身与已有对应 hint 的原库由 `check-infer` 覆盖，
跳过以免重复报告。
