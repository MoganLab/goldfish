# `(liii go)` 重构设计（issue 1436）

## 1. 目标

在不改变 gfcode 现有 channel/select 行为的前提下，统一 worker 任务提交 API，
收敛目前 `go-call` / `go-apply/source` / `go-result` 三套并行存在的入口，
并把未被下游使用的接口从公开入口移除。

## 2. 稳定边界（第一阶段冻结，不改语义、不改签名）

- `make-chan` / `chan?`
- `chan-send!`（2/3 参；成功返回真值、超时返回 #f、关闭抛 value-error）
- `chan-recv!`（1/2/3 参；关闭且排空返回 eof-object）
- `chan-try-send!` / `chan-try-recv!`（default 协议）
- `chan-close!`（幂等）/ `chan-closed?`
- `select`（recv/send/timeout/else 语法）
- `go` 宏（`(go (fn args...))` 源码运输语义）

上述 API 的语义冻结由现有 `goldfish/tests/liii/go/` 测试保证，重构期间不修改其测试。

## 3. 新 worker API

### 3.1 核心原语

```scheme
(spawn-task/source source env args result-ch)
```

- `source`：过程源码表达式（lambda 列表或解析为过程的全局符号），与旧 `go-apply/source` 相同；
- `env`：自由变量捕获环境（let）；
- `args`：实参列表；
- `result-ch`：结果 channel，任务结束（含前导 import 失败）后收到**恰好一个**结果信封 `(ok value)` / `(error tag args)`；
- 返回 unspecified。

此原语即旧 `go-apply/source` 的直接重命名，语义完全不变（含前导 import 失败回传）。

### 3.2 便捷包装

```scheme
(spawn-task fn args result-ch)   ; 等价于旧 go-apply + 结果回传（自动取 procedure-source / funclet）
```

`spawn-task` 即旧 `go-apply` 的重命名，语义不变。`go-apply` 在 gfcode 中无使用，
但保留 `spawn-task` 作为 API 完整性需要的过程级入口。

### 3.3 结果访问器（新增，替代裸 list 拆包）

```scheme
(task-result-ok? r)      ; r 为 (ok value) 时 #t
(task-result-error? r)   ; r 为 (error tag args) 时 #t
(task-result-value r)    ; 取 ok 值，否则 type-error
(task-result-error-tag r)
(task-result-error-args r)
(task-result-recv! ch)          ; = 旧 go-result-recv!（成功返回值，失败重抛）
(task-result-recv! ch timeout-ms)
```

结果信封底层仍为 `(ok value)` / `(error tag args)` 裸 list（与现网一致），
访问器让下游不必依赖具体形状，未来可无痛换成 record。

### 3.4 无结果任务

`go` 宏保留不变，覆盖“不需要结果”的 fire-and-forget 场景。
`go-call` 不再作为独立入口，其等价形式为：

```scheme
(let ((discard (make-chan 1)))
  (spawn-task fn args discard))
```

但为避免为无结果任务白建 channel，提供：

```scheme
(spawn-task/ignore-result fn args)  ; 可选，见实现评估
```

> 决策：第一版**不新增** `spawn-task/ignore-result`，而是让 `go-call` 兼容包装直接
> 走旧的 `go-call` 内部路径（无结果 channel），新代码统一用 `go` 宏或 `spawn-task`。

## 4. 兼容包装（step 3）

旧接口保留一个版本，实现为对新 API 的薄包装：

| 旧接口                            | 新实现                                                                             |
| --------------------------------- | ---------------------------------------------------------------------------------- |
| `go-call fn . args`               | 保留原有无结果提交路径（内部 `%go-call-impl`），文档标记 deprecated                |
| `go-apply f args ch`              | `(spawn-task f args ch)`                                                           |
| `go-apply/source src env args ch` | `(spawn-task/source src env args ch)`                                              |
| `go-result`（宏）                 | 保持现有实现，结果 channel 语义不变；标记 deprecated，推荐显式 `spawn-task/source` |
| `go-result-recv!`                 | `(task-result-recv! ...)`                                                          |

gfcode 迁移完成后（step 4），在 step 5 删除上述旧接口。

## 5. 公开导出收敛（step 5 执行）

从 `(liii go)` 移除：

- `go-worker-count` / `go-active-worker-count` → 保留（gfcode 无使用，但 `(liii par)` 与 tools 使用 `go-worker-count`，故 `go-worker-count` **保留**；`go-active-worker-count` 仅测试使用，移入 internal）
- `make-context` / `make-timeout-context` / `context?` / `context-done?` / `context-cancel!` / `context-channel` → 移入 `(liii go internal context)` 或删除
- `spawn-fiber` / `fiber-yield!` / `fiber-scheduler-run!` / `make-fiber-chan` / `fiber-chan?` / `fiber-send!` / `fiber-recv!` → 移入 `(liii go internal fiber)`
- `%set-scheduler-idle-return!` / `%run-worker-task` / `%drain-suspended!` / `%go-spawn` → 不再从 `(liii go)` 导出；C++ worker\_loop 改为从 `(liii go internal scheduler)` 获取

注意：`src/liii_go.cpp` 的 worker 初始化 `(import (liii go))` 后调用 `%set-scheduler-idle-return!` 等内部函数，
移动导出时必须同步修改 worker prelude import，否则所有 worker 启动失败。

## 6. gfcode 迁移映射（step 4）

| 位置                              | 旧                                                                                | 新                                                                                           |
| --------------------------------- | --------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------- |
| `worker-spawn.scm:56`             | `(go-apply/source (procedure-source %spawn-probe-worker) (rootlet) '() probe-ch)` | `(spawn-task/source ...)` 同名替换                                                           |
| `worker-spawn.scm:80`             | 同上                                                                              | 同上                                                                                         |
| `completion-jobs.scm:24`          | 同上                                                                              | 同上                                                                                         |
| `worker-spawn` 测试               | 同上                                                                              | 同上                                                                                         |
| `config-worker-registry-test.scm` | `(go-result () body)`                                                             | 保留（`go-result` 是宏，迁移为显式 `spawn-task/source` + 手工信封，或继续用 `go-result` 宏） |
| 6 处 `go-call`                    | `(go-call fn args...)`                                                            | `(spawn-task fn (list args...) result-ch)` 或保留 `go` 宏                                    |

`go-result` 在测试中用于验证 worker 会话的库可用性，最简单迁移是改为：

```scheme
(let ((ch (make-chan 1)))
  (spawn-task/source '(lambda () body) (rootlet) '() ch)
  (chan-recv! ch 10000))
```

但 `go-result` 捕获当前活动库列表，显式 lambda 写法行为一致（`spawn-task/source` 同样走 `%go-ship-apply`），因此可行。

## 7. 不做的事

- 不引入 executor / future / nursery 等重型抽象；
- 不改 channel 的 timeout/default/eof 协议；
- 不改 select 语法；
- 不为 context 引入强制任务取消；
- 不改变源码运输与自由变量捕获规则。

## 8. 执行状态与后续规划

> 详细规划见 `go-refactor-plan.md`（P0 / P1 / P2 与两次发版路线）。

- step 1（冻结边界）：已生效，由 `goldfish/tests/liii/go/` 现有测试保证。
- step 2（新 worker API）：已完成，`824da822a` (#1915) 新增 `spawn-task` / `spawn-task/source` / `task-result-*`，并拆出 `(liii go internal channel)` 与 `(liii go internal scheduler)`。
- step 3（兼容包装）：已完成，旧接口保留为薄包装。
- step 4（gfcode 迁移）：已完成，gfcode `577a1bdb` (#438)，`goldfish-version` 门禁上调为 `>=18.11.87`。
- step 5（删除旧接口与收敛导出）：本次重构不发版、不做版本 bump，拆为两个 PR——
  - **P0**：拆为 PR-1（迁移仓库内全部旧接口消费者到 `spawn-task` 系列 + 补齐覆盖，行为不变）与 PR-2（删除 `go-call` / `go-apply` / `go-apply/source` / `go-result` / `go-result-recv!` 及旧测试、加反向守卫）。
  - **P1**：移除 `go-active-worker-count`（观测能力转入 `(liii go internal scheduler)` 的 `%go-active-worker-count`），清理 internal 中零消费者的 `context` 与 `fiber-chan` 家族（已执行）。

第 5 节原计划中的 `%go-spawn` / `%set-scheduler-idle-return!` / `%run-worker-task` / `%drain-suspended!` 已由 #1915 / #1919 从 `(liii go)` 导出移除；`src/liii_go.cpp` 的 worker prelude 已同步改为 `(only (liii go internal scheduler) ...)`。

第 7 节「不改 select 语法」「不改 channel 的 timeout/default/eof 协议」在 P0 / P1 中继续有效；是否进一步收敛 `select` 取决于 `go-refactor-plan.md` 第 6 节的定位决策。
