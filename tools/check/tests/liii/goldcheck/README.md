# (liii goldcheck) 模块函数分类索引

Goldfish Scheme 代码规范检查器顶层入口，整合各检查规则、命令行解析、缓存与违规报告输出。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、命令行解析与主入口

- `main` - 运行 check 命令行工具主入口
- `make-check-arg-parser` - 构造 check 工具命令行参数解析器

### 二、全量与增量规则检查

- `check-files` - 批量执行全部启用的规则检查
- `check-file` - 对单个源文件执行各项常规语法与结构规则检查

### 三、子模块重导出函数

以下函数由各专用子模块实现并由顶层库重导出，详见各子模块文档：

- [`(liii goldcheck analysis)`](analysis/README.md): `resolve-library`, `normalize-import-mapping`, `reexport-owner`, `procedure-arity`
- [`(liii goldcheck arity)`](arity/README.md): `check-arity`
- [`(liii goldcheck cache)`](cache/README.md): 规则缓存
- [`(liii goldcheck collect)`](collect/README.md): 文件收集与目标解析
- [`(liii goldcheck config)`](config/README.md): 配置读取与校验
- [`(liii goldcheck layer)`](layer/README.md): 分层依赖检查
- [`(liii goldcheck layer-config)`](layer-config/README.md): 域与层配置解析
- [`(liii goldcheck layer-locate)`](layer-locate/README.md): 域与层定位
- [`(liii goldcheck no-comment)`](no-comment/README.md): `check-no-comment`
- [`(liii goldcheck no-glue)`](no-glue/README.md): `check-no-glue`
- [`(liii goldcheck only)`](only/README.md): 单规则配置
- [`(liii goldcheck path)`](path/README.md): 路径归一化与排除匹配
- [`(liii goldcheck record-alist-misuse)`](record-alist-misuse/README.md): `check-record-alist-misuse`
- [`(liii goldcheck record-export)`](record-export/README.md): `check-record-export`
- [`(liii goldcheck report)`](report/README.md): 违规报告与退出
- [`(liii goldcheck rules)`](rules/README.md): `check-file-lines`, `check-tree-depth`, `format-violation`, `display-help`
- [`(liii goldcheck type-hint)`](type-hint/README.md): `check-type-hint`, `check-type-hint-all`, `scan-hint-libs`
- [`(liii goldcheck unbound-identifier)`](unbound-identifier/README.md): `check-unbound-identifier`
- [`(liii goldcheck unit-test)`](unit-test/README.md): `check-unit-test`
- [`(liii goldcheck unused-binding)`](unused-binding/README.md): `check-unused-binding`
- [`(liii goldcheck unused-import)`](unused-import/README.md): `check-unused-import`

## 源码注释规范

`tools/check/` 自身的源代码同样遵守 `no-comment` 规则：禁止分号行注释、块注释
`#|...|#` 与 datum 注释 `#;`。仅以下两类注释不受限制：

- 文件开头的连续许可证注释区（由项目模板维护，规则自动豁免）。
- `gf fmt` 在多行列表闭合时生成的右括号行尾标记（如 `) ;define`、`) ;let`）。

模块设计与函数契约统一维护在本文档体系与各 `*-test.scm` 头部，不在源码中保留
解释性注释。修改源码后运行：

```bash
bin/gf check --only no-comment tools/check/
bin/gf fmt --check tools/check/
```
