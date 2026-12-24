# (liii goldcheck record-export) 模块函数分类索引

检查 define-record-type 类型名与导出规范，禁止导出记录类型标识及占位定义。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、记录类型导出规则检查
- `check-record-export` - 检查文件是否违规导出记录类型名或存在占位定义

`<xxx>` 形状的符号是记录类型的句法标识（R7RS/SRFI 9），不对应运行时的
Scheme 绑定，不得导出，也不得占位定义。export 条目可为符号或
`(rename inner outer)`，两个位置的 `<xxx>` 均违规。占位定义
`(define <xxx> '<xxx>)` 为自引用 quote，用于规避导出检查；[1292] 开启
`symbol-quote?` 后 reader 将 `'x` 读为 `(quote x)`，直接与 `quote` 比对。
递归扫描真实代码句法树，quoted 数据与 quasiquote 模板不是可执行定义；
`begin` 的直接子表保留占位定义检查，同时递归发现局部记录定义。
