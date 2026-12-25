# `(liii go)` 下游依赖盘点（issue 1436）

> 统计时间：分支 `da/1436/liii_go_refactor_01`，唯一已知下游为 `~/git/gfcode`。
> 统计方式：对 `gfcode` 下所有 `*.scm` 做 `(api-name` 形式调用匹配（含测试）。

## 1. 使用量汇总

| API | 使用文件数 | 说明 |
|---|---:|---|
| `make-chan` | 116 | 事件通道、worker 通信、abort 通道 |
| `chan-send!` | 106 | 大量 2 参和带 timeout 的 3 参形式 |
| `chan-try-recv!` | 122 | 几乎全部使用 `(chan-try-recv! ch #f)` |
| `chan-recv!` | 35 | 含 1/2/3 参形式，timeout+default 常见 |
| `chan-close!` | 27 | 任务结束关闭、测试清理 |
| `chan-try-send!` | 21 | 控制信号投递（含 #f 作为载荷的场景） |
| `chan?` | 11 | 主要是状态 record 字段谓词测试 |
| `chan-closed?` | 6 | highlight / login / diff-worker |
| `go`（宏） | 16 | `(go (fn arg ...))` 后台 worker 启动 |
| `select` | 8 | diff-worker 真实使用，其余多为本地 select 函数名（误报已剔除） |
| `go-call` | 6 | 测试中的延时 abort、plan-mode / questionnaire 测试 worker |
| `go-apply/source` | 3 | `worker-spawn.scm`、`completion-jobs.scm`、worker-spawn 测试 |
| `go-result` | 1 | `config-worker-registry-test.scm`（2 处调用） |
| `go-apply` | 0 | — |
| `go-result-recv!` | 0 | gfcode 直接拆 `(car res)` / `(cadr res)` |
| `go-worker-count` | 0 | — |
| `go-active-worker-count` | 0 | — |
| `make-context` | 0 | 唯一匹配是 plan-mode 测试自定义的同名局部函数，非 `(liii go)` |
| `make-timeout-context` | 0 | — |
| `context?` / `context-done?` / `context-cancel!` / `context-channel` | 0 | — |
| `spawn-fiber` / `fiber-*` | 0 | — |
| `%set-scheduler-idle-return!` / `%run-worker-task` / `%drain-suspended!` / `%go-spawn` | 0 | 仅库内部使用 |

## 2. 调用形式分类

### 2.1 Channel（稳定核心，冻结）

- 事件总线：`(make-chan 16|64|512)` + `chan-send!`（带 1000/2000ms timeout）+ `chan-try-recv! ch #f` 轮询。
- abort 信号：`(make-chan 1|8)` + `(chan-send! ch 'abort 0)` + `chan-recv!` 带 timeout。
- worker jobs：`(make-chan 16)` + `(chan-send! jobs (list 'op args...) 1000)`。
- `chan-send!` 返回值被依赖（如 `(and (chan-send! ...) #t)`、`(catch #t (lambda () (chan-send! ...)) (lambda args #f))`）——成功/超时返回真值、关闭抛异常的行为必须保持。
- `chan-try-recv! ch #f` 依赖 default；gfcode 中确实存在 `chan-try-send!` 发送 `#f` 的用法，迁移 try-recv 协议时需注意歧义。

### 2.2 Worker 启动（重构目标）

- `(go (fn args...))`：16 处，全部满足“顶层命名函数 + 可序列化参数”，无闭包捕获需求。
- `go-call` 6 处：其中 4 处是 `(go-call (lambda (ch) (sleep ...) (chan-send! ch 'abort 0)) sig)` 匿名 lambda（依赖 procedure-source 提取）；2 处是命名函数 `run-fake` / `run-plan-session`。
- `go-apply/source` 3 处：统一模式为
  ```scheme
  (go-apply/source (procedure-source fn) (rootlet) args result-ch)
  ```
  依赖 worker 前导 import 失败也能通过 `(error tag args)` 信封回传（`%spawn-result-protocol?` 探测逻辑）。
- `go-result` 2 处（同一文件）：依赖 `(ok value)` / `(error tag args)` 裸 list 协议，接收方 `(car res)` / `(cadr res)`。

### 2.3 错误处理依赖

1. `go`：worker 异常输出 stderr，主流程不等待结果；调用方通过结果 channel 或事件 channel 感知完成。
2. `go-call`：同上；测试用 lambda 内的错误不需要回传。
3. `go-apply/source`：调用方**强依赖**错误信封回传，包括前导 import 阶段失败（`worker-spawn.scm` 的 `%probe-result-protocol?` 用此区分新旧实现）。
4. `go-result`：`(ok value)` 信封；调用方自己拆包，未用 `go-result-recv!`。
5. `chan-send!` 向已关闭 channel 抛异常的行为被 `catch` 利用（app-queue.scm、bash.scm 等）。

## 3. 稳定边界（冻结）

第一阶段不动：

- `make-chan` / `chan?`
- `chan-send!` / `chan-recv!`（1/2/3 参形式与返回值协议）
- `chan-try-send!` / `chan-try-recv!`（default 协议）
- `chan-close!` / `chan-closed?`
- `select` 现有语法（recv/send/timeout/else 四种 clause）
- `go`（`(go (fn args...))` 宏形式与源码运输语义）

## 4. 重构目标（worker API）

- `go-call`、`go-apply/source`、`go-result`：统一为一个新的任务提交接口（见 step 2 设计），旧接口作为兼容包装保留至 gfcode 迁移完成。
- `go-apply`：gfcode 无使用，可在迁移完成后随旧 API 一并移除。
- `go-result-recv!`：gfcode 无使用，但新 API 应提供更安全的访问器替代裸 list 拆包。
- `go-worker-count` / `go-active-worker-count`：gfcode 无使用，可移出主入口或保留为内部。
- `make-context` / `context-*`：gfcode 无使用，移出公开入口。
- `spawn-fiber` / `fiber-*`：gfcode 无使用，移入 internal。
- `%*` 内部接口：从 `(liii go)` 导出列表移除。
