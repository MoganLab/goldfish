# (liii goldcheck type-hint) 模块函数分类索引

type-hint 规则校验各板块 `hint/` 下 hint 库的结构与签名合法性。只读源码数据
（read 后遍历），不 eval、不加载被检查的库。hint 库目录按 domain 推导（与 tests
目录同源），即 `r7rs/hint`、`goldfish/hint`、`library/hint` 与 `tools/<tool>/hint`。

单文件检查为三层结构：

1. 目标库自身 hint 与原库匹配（`check-type-hint`：A1-B7）；
2. import 闭包中各库的 hint 匹配（`check-dep-hints`，同一套规则）；
3. 综合 hint 环境对原库函数体做类型推断（`check-infer`）。

有自身 hint 的库执行 ① ② ③；无 hint 的库执行 ② 与 import 环境推断
（`check-file-infer`）。命令行入口的状态行按目标可达 hint 显示，无目标时回退
全仓总览；全局扫描时跳过已由 `check-type-hint-file` 完整检查的目标 hint 文件，
避免同一违规重复报告，跨文件重复登记检查仍需全量 hint 文件参与。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、Hint 库扫描与校验
- `scan-hint-libs` - 扫描仓库中全部 hint 库文件路径
- `check-type-hint` - 对单个 hint 库文件执行完整的规则校验
- `check-type-hint-all` - 对全量 hint 库执行校验并聚合违规
- `check-type-hint-duplicates` - 检查跨 hint 库之间是否存在同名签名的重复声明（由 owner 子模块实现）
- `check-type-hint-file` - 对任意源码文件做 type-hint 检查的顶层入口

### 二、覆盖状态展示
- `type-hint-status-lines` - 生成 hint 库覆盖状态的摘要文本行列表
- `display-type-hint-statuses` - 向终端打印 hint 库覆盖状态摘要

## 子模块文档

- [`(liii goldcheck type-hint checks)`](checks/README.md) - Hint 库自身结构校验与原库交叉校验
- [`(liii goldcheck type-hint compat)`](compat/README.md) - 类型兼容判断
- [`(liii goldcheck type-hint env)`](env/README.md) - 类型环境构建与覆盖率评估
- [`(liii goldcheck type-hint hint-data)`](hint-data/README.md) - 名称与路径推导、签名解析
- [`(liii goldcheck type-hint infer)`](infer/README.md) - 函数体调用类型推导
- [`(liii goldcheck type-hint narrow)`](narrow/README.md) - 类型与控制流收窄
- [`(liii goldcheck type-hint owner)`](owner/README.md) - 签名归属与重复校验
- [`(liii goldcheck type-hint parse)`](parse/README.md) - define-library 文件只读解析
- [`(liii goldcheck type-hint target)`](target/README.md) - 依赖 hint 结构检查
- [`(liii goldcheck type-hint type)`](type/README.md) - 表达式类型推导
- [`(liii goldcheck type-hint util)`](util/README.md) - 字符串与列表处理
- [`(liii goldcheck type-hint value)`](value/README.md) - 表达式类型聚合
