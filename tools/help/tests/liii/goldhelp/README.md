# (liii goldhelp) 模块函数分类索引

gf help 工具：命令帮助信息。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `main`
- `load-gfproject`
- `get-tool-description`
- `display-help`
- `find-tool-readme`

## 代码规范

`tools/help/` 在 `gf_check.json` 中单独启用 `no-comment` 规则，其余源码目录通过
`excludes` 豁免。该目录下的源代码禁止出现解释性注释（分号行注释、块注释
`#|...|#` 与 datum 注释 `#;`），仅以下两类注释不受限制：

- 文件开头的连续许可证注释区（由项目模板维护，规则自动豁免）。
- `gf fmt` 在多行列表闭合时生成的右括号行尾标记（如 `) ;define`、`) ;let`），
  这类标记由格式化器自动维护，`no-comment` 规则识别后予以豁免。

新增或修改源文件后，运行 `bin/gf check --only no-comment tools/help/` 确认
合规；运行 `bin/gf fmt --check tools/help/` 确认格式化标记保持一致。
