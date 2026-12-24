# (liii goldcheck type-hint value) 模块函数分类索引

值形式表达式（如 cond）的类型推导与聚合。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、表达式类型聚合
- `infer-cond` - 推导 cond 表达式各分支末尾返回值的聚合类型

cond 作为表达式时，其类型为各子句末表达式的聚合。类型成员列表展开 `(or ...)`、
单类型包成列表；成员列表去重后聚合为类型，空列表为 `#f`。任一成员 unknown 则
整体 unknown。`=>` 子句与空 body 保守 unknown；无 else 时并入假值。
