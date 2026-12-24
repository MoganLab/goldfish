# (liii goldfmt config) 模块函数分类索引

gf fmt 的多语言配置加载（`gf_fmt.json`）。该文件三合一承载了原 `gfformat.json`（扫描范围）与 `gfexclude.json`（排除）：

```
{
  "cpp":    { "suffix": ["hpp","cpp","h","c","cc","cxx"], "path": ["src"],
              "exclude": [{"path":"src/s7*","reason":"..."}, "tests"] },
  "scheme": { "suffix": ["scm"], "path": ["goldfish","tools"],
              "exclude": ["tests"] }
}
```

字段语义：

- `suffix` —— 后缀字符串数组（不带点），如 `["hpp","cpp"]`。
- `path` —— 根目录/文件字符串数组，仓库批量模式时递归收集。
- `exclude` —— 该语言专属排除，支持两种格式：纯字符串 `"src/s7*"` 或对象 `{"path":"...","reason":"..."}`，支持通配符 `*`。

配置文件放在项目根（`g_project-root`，即 `gfproject.json` 所在目录）。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `load-fmt-config`
- `config-exists?`
- `fmt-config-goldfish-version`
- `lang-suffixes`
- `lang-paths`
- `lang-excludes`
- `lang-binary`
- `default-suffixes`
- `exclude-entry->path`
- `parse-exclude-array`
