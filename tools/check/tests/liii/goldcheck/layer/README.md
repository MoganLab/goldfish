# (liii goldcheck layer) 模块函数分类索引

架构分层规则检查核心实现，包含库名解析、import 依赖提取与分层依赖合规检查。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、分层规则检查
- `check-layer-order` - 检查源码文件集合是否违反分层依赖规则
- `file-imports` - 从源文件读取所有 import 的库名
- `path->lib-name` - 将源码文件相对路径推导为库名

库名按目录约定推导：在路径段中寻找结构锚点（`goldfish/liii|srfi|scheme/...`、
`library/liii|srfi/...`、`r7rs/scheme/...` 或 `tools/T/liii/...`），锚点之后、
文件名之前的段构成库名。import 子句内容支持 R7RS 修饰形式（`(rename (liii x)
a b)` / `(only ...)` 等），递归提取库说明符。单个 import 判定：同域不向上放行
（同层交由环检测）、跨域须在 `depends-on` 闭包内、未登记报 `unknown`。
