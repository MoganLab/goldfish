# r7rs/hint — R7RS 类型接口库

`r7rs/hint/scheme/` 下的 `(hint scheme <lib>)` 系列库为对应的 R7RS `(scheme <lib>)` 库提供类型签名数据，供 `gf check type-hint` 规则查询。这些库只提供类型签名数据，不导出对应 `(scheme <lib>)` 的任何过程，也不导入其他 hint 库，因此可以被独立加载。

## 库列表

- `(hint scheme base)` — `(scheme base)` 的类型接口
- `(hint scheme case-lambda)` — `case-lambda` 是语法形式：接收子句列表，每个子句为 `(形参列表 体)`，体在参数个数匹配时求值
- `(hint scheme char)` — `(scheme char)` 的类型接口
- `(hint scheme complex)` — `(scheme complex)` 的类型接口
- `(hint scheme cxr)` — R7RS 6.4：cxr 组合子对 car/cdr 路径求值，参数为成对列表，结果为路径末端的元素（类型不定）
- `(hint scheme eval)` — `(scheme eval)` 的类型接口
- `(hint scheme file)` — `(scheme file)` 的类型接口
- `(hint scheme inexact)` — `(scheme inexact)` 的类型接口
- `(hint scheme lazy)` — `promise` 为记录类型，类型名取记录谓词 `promise?`
- `(hint scheme load)` — `(scheme load)` 的类型接口
- `(hint scheme process-context)` — `(scheme process-context)` 的类型接口
- `(hint scheme read)` — `(scheme read)` 的类型接口
- `(hint scheme repl)` — `(scheme repl)` 的类型接口
- `(hint scheme time)` — `(scheme time)` 的类型接口
- `(hint scheme write)` — `(scheme write)` 的类型接口
