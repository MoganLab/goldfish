# (liii goldtest-runner) 模块函数分类索引

gf test 测试执行器：串行与并行拉起测试子进程，含 tools 目录测试缓存接入。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `goldfish-cmd`
- `run-test-file`
- `run-tests-parallel`
- `%parallel-result`
- `%run-one-parallel-test`
- `%parallel-cached-result`
- `%process-exit-code`
- `%captured-stdout`
- `%captured-stderr`
- `%test-rerun-line`

### 缓存控制

- `*test-cache-force*`
- `set-test-cache-force!`
- `test-cache-force?`
- `%cache-check`
- `%cache-record`

### 报告渲染（转发自 (liii goldtest-runner-report)）

- `display-fail-log`
- `cleanup-log`
- `failed-test-files`
- `display-summary`
- `%dump-captured-tail`
- `%report-test-failure`
- `cached-count-bump!`
- `cached-count-reset!`
- `%count-cached-results`
- `%progress-prefix`
- `%print-progress-marker`
- `%build-indexed-vec`

## 运行机制

每个测试文件在独立子进程中执行：`stdin` 接 `/dev/null`，默认超时 300s，
可由环境变量 `GOLDFISH_TEST_TIMEOUT` 覆盖（单位秒，须为不小于 1 的实数，
见 `%test-timeout-seconds`）。

### 执行上下文

`%test-execution-context` 按 domain 解析测试执行环境：`--all` 从项目根聚合
所有 domain，但执行约定与单独运行该 domain 相同——cwd 为 domain root，
路径为 root 下的 `tests/...`。`%goldfish-cmd-flags` 计算该 domain 对应的
`-m` / `-I` 执行参数，`%test-cache-key` 按实际执行参数计算，使聚合运行与单
domain 运行的缓存 Key 保持一致。

### 串行模式

`run-test-file` 先查缓存，命中则静默跳过、仅累计命中数；否则主会话直接拉起
子进程（`%run-test-process`），`stdout` 实时透传，无需截断与重跑提示。
`%run-test-process` 返回 `(exit-code . timeout?)`，`timeout?` 为 `#t` 表示被
超时强杀（exit-code 为 `-1`）。

### 并行模式

`run-tests-parallel` 通过 `(liii par)` 的 `vector-par-map` 在 worker 会话中执行。
闭包只能引用本库导出绑定；`tmo` / `cache-force` 等参数经 funclet 捕获环境以
可序列化值传入。`%run-one-parallel-test` 先查缓存，命中静默返回（不打印单行，
仅在 Summary 汇总），否则拉起子进程捕获 stdout/stderr。

主会话收集结果后统一累计缓存命中数（worker 侧库变量不可见，见
`%count-cached-results`）。

### 缓存接入

- `%cache-check`：未启用或强制绕过时返回 `#f`；`force-flag` 参数化传入 worker。
- `%cache-record`：仅 `exit-code == 0` 时写回缓存；force 模式下成功后仍刷新缓存。
- 缓存控制标志 `*test-cache-force*` 由入口在运行前通过 `set-test-cache-force!`
  设置，须由库内 setter 修改。

### 结果处置

`%parallel-result` 对并行任务结果做整体防御性 catch：报告路径出错时降级为
FAIL 结果，不让单个异常炸掉整个 runner（此前 CI 曾因处理超时结果时的访问
错误导致 runner 崩溃，掩盖真实卡点）。
