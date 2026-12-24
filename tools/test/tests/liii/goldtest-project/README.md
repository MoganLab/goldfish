# (liii goldtest-project)

从当前目录向上定位项目配置，使 `gf test` 进入 domain 目录后仍能读取
项目根部的 `gfproject.json`，并按 `depends-on` 构造完整的库搜索路径。

## 接口列表

| 函数 | 说明 |
| --- | --- |
| `%find-project-root` | 向上查找包含 `gfproject.json` 的项目根目录 |
| `%project-domains-list` | 读取当前项目的 domain 列表（回退内置） |
| `%project-domain-search-roots` | domain 根及其项目根下的镜像路径 |
| `%domain-roots` | 当前 domain 在前，按 depends-on 深度优先展开的域根 |
| `%find-domain-for-test-file` | 按测试文件路径反查所属 domain |
| `%goldfish-cmd-flags` | 计算测试子进程的 `-m` / `-I` 执行参数 |

> 以上均为 `%` 前缀内部原语，仅供同库及 `tools/test/` 内兄弟模块导入，
> 不对最终用户开放，由上层公开 API 单测覆盖。

## 项目根定位

`%find-project-root` 从给定目录开始向上查找，直到出现 `gfproject.json`
（`%config-path`）或抵达文件系统根（`parent == dir` 时返回 `#f`）。

`%project-domains-list` 读取项目根的 `gfproject.json`，经
`gfproject-read-file` / `gfproject-extract-domains` 解析后构造 domain 列表；
当未找到项目根或域列表为空时回退到 `gfproject-domains-list`（内置）。
每个 domain 为带 `name` / `root` / `depends-on` / `mode` / `tests` 字段的
alist（`%json-domain->domain`）。

## domain 搜索路径

`%project-domain-search-roots` 收集各 domain 的 `root`（去除尾部 `/`），
并在找到项目根时追加其项目根下的镜像路径，用于跨 domain 解析库导入。

`%find-domain-for-test-file` 按测试文件路径反查所属 domain：优先按 domain 的
`tests` 前缀匹配，命中 `tests/` 前缀时再校验 cwd 是否落在该 domain root 下。

## 依赖展开顺序

`%domain-roots` 将当前 domain 放在最前，按 `depends-on` 深度优先展开域根：
`seen` 列表同时承担去重与防环职责；域根去重后逆序返回。

`%builtin-domain-roots` 列出已内置在 `*load-path*` 的域根（如 `goldfish/`、
`r7rs/`、`library/` 等），运行其测试时无需 `-I` 追加搜索路径
（`%include-flag` 跳过），其余域根生成 `-I <root>` 标志。

`%goldfish-cmd-flags` 综合上述结果，按 domain mode（默认 `r7rs`）与展开域根
拼接出测试子进程的 `-m <mode> -I <root>...` 执行参数。
