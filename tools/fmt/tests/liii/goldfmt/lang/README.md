# (liii goldfmt lang) 模块函数分类索引

gf fmt 语言注册表。

语言处理器抽象层：把“按语言收集文件、格式化、逐文件检查”做成通用框架，各语言（`scheme-fmt` / `cpp-fmt` / 未来的 `python-fmt` …）只实现一组同名过程并注册进来。

`handler` 是一个关联列表，键为符号。统一协议：

```
((name         . 'scheme)
 (label        . "Scheme")                 ; 人类可读名，用于日志
 (extensions   . (".scm" ".sld"))          ; 该语言处理的后缀列表（带点）
 (collect      . (lambda (cfg) ...))       ; 从 cfg 的 path 收集文件列表（仓库批量）
 (format-files . (lambda (files cfg) ...)) ; 批量格式化，返回 (total updated cached)
 (format-file  . (lambda (path dry-run excludes) ...))        ; 单文件格式化
 (format-directory . (lambda (dir exts excludes dry-run) ...)); 目录递归格式化
 (check-file   . (lambda (path cfg) ...))) ; 单文件检查 -> #t(已格式化)/#f
```

仓库批量/check 的方法接 `cfg`（handler 内部用 `goldfmt-config` 访问器自取本语言配置）；单文件/目录的方法接调用方传入的后缀/excludes（带路径参数模式无完整 cfg）。主入口按文件后缀查注册表派发，不硬编码任何语言。新增语言只需注册 handler。

通用 exclude 匹配（精确 + glob `*`）与文件收集也在此提供，供各 handler 复用。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `register-lang!`
- `lang-list`
- `lang-ref`
- `lang-name`
- `lang-label`
- `lang-extensions`
- `extensions-for-lang-name`
- `lang-for-extension`
- `lang-for-extensions`
- `lang-for-name`
- `path-matches-exclude?`
- `file-excluded?`
- `collect-files`
- `collect-files-dfs`
- `fmt-extract-error-message`
- `print-fmt-failure`
- `print-fmt-result-line`
