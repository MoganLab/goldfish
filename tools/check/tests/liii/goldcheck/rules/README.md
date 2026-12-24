# (liii goldcheck rules) 模块函数分类索引

`(liii goldcheck rules)` 提供了 `gf check` 工具的核心检查规则、违规格式化与帮助展示功能。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
gf doc "函数名"
```
或者指定库名：
```bash
gf doc liii/goldcheck/rules "函数名"
```

## 函数分类索引

### 一、代码度量规则
- `check-file-lines` - 统计单个文件的物理代码行数并校验行数上限
- `check-tree-depth` - 逐顶级表达式度量语法树嵌套深度并校验深度上限
- `check-no-crlf` - 检测文件是否包含 CRLF 换行符

### 二、违规报告与帮助信息
- `format-violation` - 将单条违规记录格式化为统一的终端报告字符串

度量辅助：定位仓库根优先 `g_project-root`，不可用时从 cwd 向上找含 `goldfish/`
目录与 `gf_check.json` 的目录；文件第 n 行（1 起）失败或越界返回 `#f`；表达式
文本在源码行内的插入符标记跨行等不可定位时返回 `#f`；type-hint 违规的源码
片段由违规行内容与冲突表达式标记组成。

### 三、单元测试子模块重导出
- `check-unit-test` - 重导出自 `(liii goldcheck unit-test file)`
- `check-unit-test-dirs` - 重导出自 `(liii goldcheck unit-test dirs)`
