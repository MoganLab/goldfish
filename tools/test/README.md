# gf test - Goldfish Scheme Test Runner

## Usage

```bash
gf test [options] [PATH|PATTERN]
```

## Examples

```bash
# Run all tests
gf test

# Run tests in a directory (auto-detects tests/ in path)
gf test tools/doc/tests/
gf test tools/doc/tests/liii/golddoc/

# Run tests in project tests directory
gf test tests/liii/string/

# Run a specific test file
gf test string-test.scm
gf test tests/liii/json-test.scm

# Run tests matching a pattern
gf test string

# Run only test files changed since a git revision
gf test --changed-since=HEAD
gf test --changed-since=main

# Show full output for failed tests (default: last 20 lines per stream)
gf test -V tests/liii/json/
gf test --verbose tests/liii/json/
```

## Description

The `test` command runs all `*-test.scm` files under the `tests/` directory.

### Auto-Detection of tests/ Directory

If the path contains `/tests/`, the command will automatically switch to the parent
directory before running tests:

- `gf test tools/doc/tests/` - Changes to `tools/doc/` and runs tests from `tests/`
- `gf test tools/doc/tests/liii/golddoc/` - Changes to `tools/doc/` and runs tests from `tests/liii/golddoc/`

This is equivalent to:

```bash
cd tools/doc && gf test tests/
```

### Filter Options

You can filter tests by:

- **Directory**: `gf test tests/liii/string/` runs all tests in that directory
- **File**: `gf test string-test.scm` runs a specific test file
- **Pattern**: `gf test string` runs tests whose path contains "string"
- **Changed files**: `gf test --changed-since=HEAD` runs changed `*-test.scm` files

`--changed-since` uses `git diff --name-only` and does not include changed dependents.

### Verbose Output

By default, failed tests show only the last 20 lines of captured stdout/stderr,
plus a hint line with the full rerun command for that single test:

```
    (output truncated; rerun to see all lines: cd ~/git/goldfish/r7rs && .../bin/gf -m r7rs tests/r7rs-test.scm)
```

Pass `-V` / `--verbose` to disable truncation and show the full output inline.

## Notes

- Test files must end with `-test.scm`
- The command returns exit code 0 if all tests pass, non-zero otherwise

## 运行机制

每个测试文件在独立子进程中执行：`stdin` 接 `/dev/null`，默认超时 300s，
可由环境变量 `GOLDFISH_TEST_TIMEOUT` 覆盖（单位秒，须为不小于 1 的实数）。

- **串行模式**（`-j 1`）：主会话直接拉起子进程，`stdout` 实时透传，
  无需截断与重跑提示。
- **并行模式**（`-j > 1`）：通过 `(liii par)` 的 `vector-par-map` 在 worker 会话中
  执行，逐文件原子打印进度与失败诊断；主会话收集结果后统一累计缓存命中数
  （worker 侧库变量不可见）。并行闭包经 funclet 捕获环境，以可序列化值
  传入 `tmo` / `cache-force` 等参数，只能引用主库导出绑定。

退出码语义：`0` 为正常退出；`-1` 为已确认的执行超时（被强杀）；`-2` 为
子进程启动失败（C++ 层在 `stderr` 给出原因），不得误报为超时。

## 测试缓存

`tools/` 目录下的测试启用 Action Cache（借鉴 Pants
ProcessCacheScope.SUCCESSFUL 模型），仅缓存成功（`exit-code=0`）的结果，
失败绝不缓存。缓存 Key 由四因子联合构成：

1. 解释器二进制哈希（`executable` 内容的 SHA-256）
2. 测试文件规范标识与内容哈希
3. `tools` 内部递归依赖哈希（含引导文件、`tests/resources/`、`@test-depends`）
4. 执行参数标志（`-m`、`-I` 等 domain 执行参数）

缓存根目录为 `~/.cache/goldfish/test/<version>/`，分片路径为
`<base>/<前2位hash>/<剩余62位hash>`。可通过 `--clear-cache` 清空，`--force` /
`--no-cache` 强制绕过缓存。

单个测试文件目标（`arg-type` 为 `file`）会自动绕过缓存读取、每次真实执行，
成功后仍写缓存以供后续批量运行命中。

测试文件头部可声明指令：`; @test-no-cache` 强制该测试不缓存；
`; @test-depends: <path>` 追加额外的依赖文件或目录。

## 模块导航

Scheme 层实现拆分为以下库，各自的设计说明与函数分类索引位于对应测试目录的
`README.md`：

| 库                              | 职责                                       | 文档                                                                                       |
| ------------------------------- | ------------------------------------------ | ------------------------------------------------------------------------------------------ |
| `(liii goldtest)`               | 子命令入口：参数解析、文件筛选、执行与汇总 | [tests/liii/goldtest/README.md](tests/liii/goldtest/README.md)                             |
| `(liii goldtest-args)`          | 命令行参数解析与 jobs 语义                 | [tests/liii/goldtest-args/README.md](tests/liii/goldtest-args/README.md)                   |
| `(liii goldtest-route)`         | 分支感知的智能路由                         | [tests/liii/goldtest-route/README.md](tests/liii/goldtest-route/README.md)                 |
| `(liii goldtest-project)`       | 项目配置定位与 domain 搜索路径             | [tests/liii/goldtest-project/README.md](tests/liii/goldtest-project/README.md)             |
| `(liii goldtest-cache)`         | Action Cache Key 与缓存读写                | [tests/liii/goldtest-cache/README.md](tests/liii/goldtest-cache/README.md)                 |
| `(liii goldtest-cache-deps)`    | 依赖递归解析与缓存指令                     | [tests/liii/goldtest-cache-deps/README.md](tests/liii/goldtest-cache-deps/README.md)       |
| `(liii goldtest-runner)`        | 子进程执行、缓存接入与并行调度             | [tests/liii/goldtest-runner/README.md](tests/liii/goldtest-runner/README.md)               |
| `(liii goldtest-runner-report)` | 失败诊断与 Summary 渲染                    | [tests/liii/goldtest-runner-report/README.md](tests/liii/goldtest-runner-report/README.md) |

## 源码注释规范

`tools/test/` 的源代码遵守 `no-comment` 规则：禁止分号行注释、块注释
`#|...|#` 与 datum 注释 `#;`。仅以下两类注释不受限制：

- 文件开头的连续许可证注释区（由项目模板维护，规则自动豁免）。
- `gf fmt` 在多行列表闭合时生成的右括号行尾标记（如 `) ;define`、`) ;let`）。

模块设计与函数契约统一维护在本文档体系与各 `*-test.scm` 头部，不在源码中保留
解释性注释。修改源码后运行：

```bash
bin/gf check --only no-comment tools/test/
bin/gf fmt --check tools/test/
```
