# `(liii go)` 重构执行规划（issue 1436）

> 本文是 `go-refactor-design.md`（原始设计，step 1–5）的后续执行规划：
> step 1–4 已完成；P0（PR-1 #1958、PR-2 #1962）与 P1 已完成，其余改进归入 **P2**。
> 统计与结论基于 goldfish `main`（`a57670e86`）与 gfcode `main`（`577a1bdb`）。

## 1. 当前状态

### 1.1 goldfish 侧已落地

| commit                                    | 内容                                                                                                                                                                                                                                                                                                                      |
| ----------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `824da822a` (#1915)                       | 新增 `spawn-task` / `spawn-task/source` / `task-result-*`；拆出 `(liii go internal channel)`（`make-chan` / `chan?` / `chan-close!` / `chan-closed?`）与 `(liii go internal scheduler)`（fiber、context、worker 钩子）；`context-*` / `fiber-*` / `%go-spawn` 移出公开导出；`library/liii/fs-watch.scm` 改用 `g_go-spawn` |
| `3ca6c7cf3` (#1919)                       | `%set-scheduler-idle-return!` / `%run-worker-task` / `%drain-suspended!` 移出公开导出；`src/liii_go.cpp` worker prelude 改为 `(only (liii go internal scheduler) ...)`；`go-test.scm` 增加泄漏断言                                                                                                                        |
| `87c26409c` (#1958) / `80c1d9678` (#1962) | P0 PR-1 / PR-2：迁移仓库内消费者到 `spawn-task` 系列并删除 5 个旧 worker 接口（见 2.1、第 3 节）                                                                                                                                                                                                                          |
| `7b86d465d` (#2049)                       | P1：移除 `go-active-worker-count`（转入 internal `%go-active-worker-count`），清理零消费者的 `context` 与 `fiber-chan` 家族（见第 4 节）                                                                                                                                                                                  |

协程化系列（worker 内阻塞调用改为挂起当前 fiber、让出物理线程）：

| commit                                    | 内容                                                                                           |
| ----------------------------------------- | ---------------------------------------------------------------------------------------------- |
| `ef5608db9` / `e7ffd1073` (#2018 / #2020) | 修复 select 发送复合载荷、rendezvous 配对、自配对与多分支重复交付                              |
| `c6f590b05` (#2025)                       | 消除 select 探测与等待登记之间的丢失唤醒竞态                                                   |
| `76988089e` (#2013) / `0bbeb7832` (#2028) | 修复无缓冲 channel 与非阻塞收发配对、缓冲 channel 发送 watcher 残留                            |
| `cbf668e6b` (#2030)                       | 重构 `select_impl`，将等待对象生命周期与物理线程阻塞解耦（协程化 Step 1）                      |
| `6439631d7` (#2029)                       | 支持无 timeout `select` 的协程级挂起与恢复                                                     |
| `e565e0d35` (#2031)                       | `GoTimer` 支持通用回调，支持带 timeout `select` 的协程级挂起与超时裁决                         |
| `8eece53e1` (#2036)                       | 带 timeout 的 `chan-recv!` / `chan-send!` 在调度器上下文中走协程级挂起（复用 `%fiber-select`） |
| `a52cedcca` (#2044)                       | 修复协程级 select 丢失唤醒与残留 gate 事件（原子 arm/disarm 与单次消费）                       |

当前公开导出见 1.3（P0/P1 后的最新面）。基线：`bin/gf test goldfish/tests/liii/go/` → 44/44 PASS。

### 1.2 gfcode 侧已落地

`577a1bdb` (#438)：迁移到 `spawn-task` 系列并清理旧接口。

- `worker-spawn.scm`：去掉能力探测，改为 `goldfish-version >= 18.11.87` 运行时门禁；改用 `spawn-task/source` + `task-result-*`。
- `completion-jobs.scm`：改用 `spawn-task/source` + `task-result-ok?` / `task-result-value`。
- 6 处 `go-call` → `go` 宏（匿名 lambda 改为命名函数 `delay-abort`）。
- `config-worker-registry-test.scm`：改用 `spawn-task`。
- `gfproject.json`：`goldfish-version` 由 `>=18.11.84` 上调为 `>=18.11.87`。

### 1.3 当前 `(liii go)` 公开导出

| 分类    | 导出                                                                                                                            |
| ------- | ------------------------------------------------------------------------------------------------------------------------------- |
| channel | `make-chan` `chan?` `chan-send!` `chan-recv!` `chan-try-recv!` `chan-try-send!` `chan-close!` `chan-closed?` `select`           |
| 任务    | `go`（宏）、`spawn-task`、`spawn-task/source`                                                                                   |
| 结果    | `task-result-ok?` `task-result-error?` `task-result-value` `task-result-error-tag` `task-result-error-args` `task-result-recv!` |
| 观测    | `go-worker-count`（`go-active-worker-count` 已在 P1 移入 internal `%go-active-worker-count`）                                   |

旧接口 `go-call` `go-apply` `go-apply/source` `go-result`（宏） `go-result-recv!` 已在 P0 PR-2（#1962）删除。

注：1.4 及以下 gfcode 统计为 P0/P1 前的历史盘点快照；gfcode 迁移后实际使用 `go`（38 处）、`spawn-task*` 与 `task-result-*`，不使用旧接口、`go-worker-count` 或 `go-active-worker-count`。

### 1.4 gfcode 实际使用（`577a1bdb` 时点 grep 计数，含注释与同名局部定义）

| API                 | 使用量                                                                                                                                                                                      | 备注                                                                                                                   |
| ------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------: | ---------------------------------------------------------------------------------------------------------------------- |
| `make-chan`         | 314                                                                                                                                                                                         |                                                                                                                        |
| `chan-send!`        | 293                                                                                                                                                                                         | 2 参与带 timeout 的 3 参形式                                                                                           |
| `chan-try-recv!`    | 356                                                                                                                                                                                         | 几乎全部 `(chan-try-recv! ch #f)`                                                                                      |
| `chan-recv!`        | 84                                                                                                                                                                                          | 含 1 参（fiber 路径）/ 2 参 / 3 参（timeout + default）                                                                |
| `chan-close!`       | 49                                                                                                                                                                                          |                                                                                                                        |
| `chan?`             | 49                                                                                                                                                                                          |                                                                                                                        |
| `chan-try-send!`    | 38                                                                                                                                                                                          |                                                                                                                        |
| `chan-closed?`      | 14                                                                                                                                                                                          |                                                                                                                        |
| `select`            | 1 处真实调用                                                                                                                                                                                | `app/gfcode/app/interactive/diff-worker.scm:168`，仅用「recv clause + 绑定 + body」，未用 timeout / else / `=>` / send |
| `go`（宏）          | 38 处 / 20 文件                                                                                                                                                                             | 全部「顶层命名函数 + 可序列化参数」                                                                                    |
| `spawn-task/source` | 2 处                                                                                                                                                                                        | `worker-spawn.scm`、`completion-jobs.scm`，统一 `(procedure-source fn) (rootlet) args ch`                              |
| `spawn-task`        | 2 处                                                                                                                                                                                        | `config-worker-registry-test.scm`                                                                                      |
| `task-result-*`     | 少量                                                                                                                                                                                        | `worker-spawn.scm`、`completion-jobs.scm`、config 测试                                                                 |
| **零使用**          | `go-call` `go-apply` `go-apply/source` `go-result` `go-result-recv!` `go-worker-count` `go-active-worker-count` `context-channel` `context-cancel!` `context-done?` `spawn-fiber` `fiber-*` | `make-context` / `context?` 的匹配为 gfcode 自身的同名局部定义或更长名字的子串，动手前需再核一次                       |

### 1.5 goldfish 仓库内剩余的旧 API / 内部依赖

1. `goldfish/liii/par.scm`：`go-apply/source`×1、`go-apply`×2、`go-worker-count`、裸信封拆包（`%par-result-error?` / `%par-rethrow!`）。
2. `library/tests/liii/subprocess/streaming/run-streaming-chunks-test.scm`：3 处 `(go-call (lambda (ch) ...) sig)`。
3. `demo/go/05_context_cancel.scm`：`import (liii go)` 后使用 `make-context` / `context-channel` / `context-cancel!`，**自 #1915 起已失效（unbound-variable），当前 main 上即为坏文件，且无测试覆盖**。
4. 旧 API 测试：`go-call-test` / `go-apply-test` / `go-apply-slash-source-test` / `go-result-test` / `go-result-recv-bang-test` / `go-active-worker-count-test`。
5. 保留即可：`tools/{check,fmt,test}` 与 `library/liii/fs-watch.scm` 使用 `go-worker-count` / `g_go-spawn`；`src/liii_go.cpp` 已用 `(only (liii go internal scheduler) ...)`。

## 2. 版本路线

本次重构**不发版、不做版本 bump**：goldfish 与 gfcode 均在 main 上演进，旧接口删除后下游消费者已先迁移完毕，无需通过版本号断点。`function-library-index.json` 在 `.gitignore` 中、不提交，`bin/gf doc --build-json` 仅用于本地验证，不进入 PR。

| 阶段         | 性质                                                                             | gfcode 影响                                                       |
| ------------ | -------------------------------------------------------------------------------- | ----------------------------------------------------------------- |
| P0           | 删除 5 个已 deprecated 的旧 worker 接口 + 迁移 goldfish 内部消费者               | 零改动，门禁保持 `>= 18.11.87`                                    |
| P1（已完成） | 公开面移除 `go-active-worker-count` + internal `context`/`fiber-chan` 死代码清理 | 零改动，门禁不变                                                  |
| P2           | 语义 / ergonomics 改进（P2-4 报错增强已完成，其余未做）                          | 仅「信封换 record」需要配套（若走 wire 保持 list 的方案则不需要） |

### 2.1 P0 拆分为两个 PR

| PR   | 范围                                                                                        | 性质                                     | 状态              |
| ---- | ------------------------------------------------------------------------------------------- | ---------------------------------------- | ----------------- |
| PR-1 | 迁移仓库内全部旧接口消费者到 `spawn-task` 系列 + 补齐覆盖                                   | 行为不变，中间态全绿，可独立 review/回滚 | ✅ 已合并（#1958） |
| PR-2 | 删除 5 个旧接口及实现、删除 5 个旧测试、`go-test.scm` 加反向守卫、README 删「兼容接口」小节 | 纯破坏性，diff 干净                      | ✅ 已合并（#1962） |

顺序约束：旧接口的「删除」与消费者的「迁移」不能拆到同一中间态——PR-1 完成并合并后再开 PR-2，否则 PR-2 与 PR-1 之间会出现 CI 红的窗口。

## 3. P0：删除已 deprecated 的旧 worker API（发版单元）

### 3.1 删除（`(liii go)` 公开导出）

`go-call`、`go-apply`、`go-apply/source`、`go-result`（宏）、`go-result-recv!`。

### 3.2 P0 不碰（留给 P1）

`go-active-worker-count`、`context` 系列、`fiber-chan` 家族、`select` 完整语法、`chan-*` 全部协议。

### 3.3 必须连带做的改动

1. **`go` 宏重新安家**：当前 `go` 展开即为 `(go-call fn arg ...)`，删接口等于给实现重新安家（改为展开到私有实现，如 `%go-fire-and-forget`），行为零变化（`procedure-source` 提取 + 参数名生成 + prelude 拼装 + 错误进 stderr）。
2. `goldfish/liii/par.scm` 迁移：`go-apply` → `spawn-task`、`go-apply/source` → `spawn-task/source`、裸信封拆包 → `task-result-error?` / `task-result-error-tag` / `task-result-error-args`。旧接口本就是薄包装，语义应完全等价。
3. `library/tests/liii/subprocess/streaming/run-streaming-chunks-test.scm`：2 处 `go-call` + 匿名 lambda → 命名函数 + `go` 宏（照 gfcode 的 `delay-abort` 写法）。
4. 删除旧测试：`go-call-test` / `go-apply-test` / `go-apply-slash-source-test` / `go-result-test` / `go-result-recv-bang-test`。
5. 同步 `goldfish/tests/liii/go/README.md`。`bin/gf doc --build-json` 重建索引仅供本地验证，索引 JSON 在 `.gitignore` 中、不提交。
6. `go-test.scm` 增加**反向守卫**：断言 `go-call` / `go-apply` / `go-apply/source` / `go-result` / `go-result-recv!` 从 `(liii go)` 不可见，防止回潮。

### 3.6 P0 删除旧测试会丢的覆盖（在 PR-1 补进现有新测试）

| 丢失的覆盖                                                       | 现有新测试                    | 处理                                                                                                                          |
| ---------------------------------------------------------------- | ----------------------------- | ----------------------------------------------------------------------------------------------------------------------------- |
| worker 前导自动 import（旧 `go-result` 用 `(liii base64)` 验证） | ❌ 无                          | 补进 `spawn-task-test.scm`                                                                                                    |
| worker 加载 boot.scm（gc 堆阈值）                                | ❌ 无                          | 改为「worker 可用 boot 提供的 R7RS 能力」间接验证（不可序列化的 *s7* 星表无法经自由变量捕获运输），补进 `spawn-task-test.scm` |
| `go-result-recv!` 收到非法结果对象 → `type-error`                | ❌ 无                          | 补进 `task-result-recv-bang-test.scm`                                                                                         |
| `go-apply` 多参数（`(lambda (a b) ...)`）                        | ❌ `spawn-task-test` 只测 1 参 | 补进 `spawn-task-test.scm`                                                                                                    |
| 异常任务后线程池仍可用                                           | ❌ 无                          | 补进 `spawn-task-test.scm`                                                                                                    |
| `go-result` 的「捕获变量列表」形式                               | 能力随宏消失                  | 用 `spawn-task` 自动捕获等价覆盖（已有），不补                                                                                |
| `go-call` 可 `apply` 动态参数列表                                | 能力随接口消失（`go` 是宏）   | 有意移除，README 写明                                                                                                         |

补覆盖只写进已有文件，不新增测试文件。

### 3.4 覆盖不降的检查点

- `go-prelude-error-test.scm`（前导 import 失败回传，gfcode `worker-spawn` 强依赖）：当前用 `go-apply/source` 与 `go-result`；在 PR-1 迁到 `spawn-task/source` + 显式 lambda，**不删除**，保留前导失败回传这条关键覆盖。
- `go-error-isolation-test.scm`、`worker-block-test.scm`、`worker-fiber-test.scm`、`cyclic-test.scm` 保持不动。
- `gensym-cross-session-1224-test.scm`、`json-symbol-cross-session-1226-test.scm`：PR-1 把调用点从 `go-apply/source` 改为 `spawn-task/source`（纯重命名），回归性质不变。
- `go` 宏的行为覆盖由 `go-test.scm` 承担；`spawn-task*` 与 `task-result-*` 已有独立测试。

### 3.5 验证

```bash
bin/gf test goldfish/tests/liii/go/
bin/gf test goldfish/tests/liii/par/
bin/gf test library/tests/liii/subprocess/streaming/
bin/gf test library/tests/liii/fs-watch/
bin/gf test tools/fmt/tests/liii/goldfmt/cache/
bin/gf fmt --changed-since=main
bin/gf check --changed-since=main
```

本次不发版、不做版本 bump；PR 后由 CI 跑全量测试即可。

## 4. P1：公开面再收敛 + internal 死代码清理（已执行）

实际执行范围（与初稿的差异见下）：

- **公开面**：`go-active-worker-count` 从 `(liii go)` 移除；C++ glue `g_go-active-worker-count` 保留，
  Scheme 侧改为 `(liii go internal scheduler)` 的 `%go-active-worker-count`（`%` 前缀内部原语），
  使「线程池按需创建与扩容」的回归测试不丢覆盖。`go-worker-count` 保留（`(liii par)` 与 `tools/*` 使用）。
- **context 家族**：删除 `make-context` / `make-timeout-context` / `context?` / `context-done?` /
  `context-cancel!` / `context-channel`、`<go-context>` 记录、6 个 internal 测试、已失效的
  `demo/go/05_context_cancel.scm` 及配对 `05_context_cancel.go`；连带删除零调用者的 C++ glue
  `g_chan-timeout-close!` 与 `GoTimer::schedule_close`（`GoTimer::schedule_callback` 为 select 超时裁决保留）。
- **fiber-chan 家族**：删除 `make-fiber-chan` / `fiber-chan?` / `fiber-send!` / `fiber-recv!` /
  `<fiber-chan>` 记录 / `*suspended-fibers*` 计数器与 `schedule-next!` 的 deadlock 分支，以及 4 个 fiber-chan
  测试；同步清理 `fiber-scheduler-run-bang-test` / `%run-worker-task-test` 中的 fiber-chan 死锁用例。
- **保留**：`spawn-fiber` / `fiber-yield!` / `fiber-scheduler-run!` / `%fiber-chan-*` /
  `%fiber-select` / gate / `%run-worker-task` / `%drain-suspended!` / `%set-scheduler-idle-return!`。
- **验证**：`bin/gf test goldfish/tests/liii/go/` 在默认 worker 与 `GOLDFISH_GO_WORKERS=1` 下均全绿，
  `bin/gf test goldfish/tests/liii/par/` 全绿，`bin/gf check` 通过。本次不发版、不做版本 bump，gfcode 零改动。

## 5. P2：语义与 ergonomics 改进（各自单独 PR）

1. **结果信封的类型安全**。推荐方案：**wire format 保持裸 list，接收侧包装**——worker 侧与 C++ 跨线程序列化完全不动，仅在主会话侧由访问器/`task-result-recv!` 之上再包一层。gfcode 零改动、风险接近零。
   备选方案（换 record）风险更高：信封在 worker 会话内以 `(list 'ok ...)` 构造、经 C++ 深拷贝跨线程传回，换 record 要求 worker 会话能构造同一 record 类型且序列化支持跨会话传输；gfcode `worker-spawn.scm` 的 `%worker-spawn-error-envelope?` 仍依赖 `(= (length result) 3)` 的 list 形状。
2. **`go` 与 `spawn-task` 的关系**。当前三者能力不对等：`go`（无结果、不捕获自由变量、要求顶层命名函数）、`spawn-task`（有信封、从 `(funclet f)` 捕获）、`spawn-task/source`（显式 source + env）。若统一到 `spawn-task`，必须补 stderr 上报，否则 fire-and-forget 的失败会从「stderr 可见」变成「buffered channel 里没人读的信封」而变静默。倾向保持分工 + 文档写清限制，统一放 P2。
3. **worker prelude 成本**。每个任务都拼「恢复 `*load-path*` + import 主会话全部活动库」的 prelude；可考虑 prelude 缓存、显式库列表或 `spawn-task` 接受 `:libs`。同时「worker import 全世界」会掩盖依赖问题。
4. **源码运输限制的报错（已完成，P2-4）**。
   - **实参不可序列化预检**：`go` / `spawn-task` / `spawn-task/source` 在 spawn 前对过程、宏、syntax、未定义值（含嵌套在 pair / vector 内的值）抛出 `type-error`，消息指明 API 名、参数序号、形参名（可得时）与原因；`spawn-task/source` 对 `src` 符号形参名不可知时省略形参名。
   - **丢弃自由变量的错误富化**：`%go-free-vars` 返回 `(captured . dropped)`，把主会话存在但不可序列化的自由变量及原因（`procedure` / `macro` / `syntax`）运输到 worker；worker 侧 `catch` handler 仅在 `tag` 为 `unbound-variable`、错误参数中出现该符号且该符号在 worker 会话 `defined?` 为假时，改写消息模板（`tag` 仍为 `unbound-variable`，信封仍为长度 3 的 `(error tag args)`）。库函数因 worker prelude / rootlet 可解析，不会触发误报。
   - 未做：`go`（fire-and-forget）的自由变量捕获 / stderr 富化（维持 `go` 宏「不捕获自由变量」语义，见第 6 节待定决策）。
5. **捕获自由变量遮蔽 worker 结果投递（已完成，P2-5）**。
   - **问题**：`spawn-task` / `spawn-task/source` 自动捕获的用户自由变量（如 `list`、`chan-send!`、`catch`、`assq` 等）此前直接按用户符号名注入外层 `let`，会遮蔽 worker 的信封组装与发送代码，导致任务无法交付结果、主会话永久死等（仅 stderr 一行 worker error）。
   - **修复**：`%go-ship-apply` 注入 worker 的 bindings 统一使用 gensym；用户自由变量收拢在内层独立 `let` 中，且仅包裹用户过程调用本身；结果信封封装与投递在内层 `let` 外部执行；同时 `task-result-recv!` 增强对 `eof-object` 的校验，对提前关闭且未收录结果的 channel 抛明确的 `value-error`。

## 6. 待定决策

1. **`(liii go)` 的定位**：通用 CSP 标准库（保守削）还是 gfcode 私有运行时（可大刀阔斧）。
   - 通用 CSP 库 → `chan-*` 协议与 `select` 完整语法不动（与 `go-refactor-design.md` 第 7 节「不改 select 语法」一致），P1 即第 4 节已执行的清理，风险低。当前按此保守定位执行。
   - gfcode 私有运行时 → 可把 `select` 收敛到 gfcode 实际使用的 recv+body 子集、进一步削 `chan-*` 冷门参数形式；但这属于「重塑」而非「清理」，建议单独立项，不要塞进 P1。削 `chan-recv!` / `chan-send!` 参数形式或 `chan-try-recv!` default 协议会直接破坏 gfcode（84 / 293 / 356 处调用）。
2. **是否重做真正的任务取消**：`context` 目前只是「到点/被取消就 close 的 channel」，没有任何取消语义。若将来需要，应作为新特性设计（context 传播进 `spawn-task`、worker 侧可观察、任务可被中止），而不是保留旧 context。
3. **`go` 是否支持捕获自由变量 / 回传结果**：决定 P2 的统一方向。
4. **是否存在已知外部 `(liii go)` 用户**：影响发版说明措辞（是否需要写明「旧 worker API 已删除」及迁移路径）。

## 7. 风险清单

| 风险                                   | 说明                                                                                                     | 缓解                                        |
| -------------------------------------- | -------------------------------------------------------------------------------------------------------- | ------------------------------------------- |
| `go` 宏实现依赖 `go-call`              | 删接口等于给实现重新安家                                                                                 | 私有实现 + `go-test.scm` 行为覆盖           |
| fiber-chan 与 deadlock 分支            | ~~删 fiber-chan 后 deadlock 分支成死代码~~（P1 已删并验证）                                              | 重点跑无 timeout fiber 路径测试             |
| `context` 无取消语义                   | 是死代码而非可复用基础设施                                                                               | ~~直接删~~（P1 已删）；取消语义按新特性重做 |
| 信封是跨会话 wire format               | 换 record 需跨会话类型一致 + 序列化支持                                                                  | 走「wire 保持 list + 接收侧包装」           |
| 本地二进制落后                         | `bin/gf.exe` 报 `18.11.86`，`xmake.lua` 为 `18.11.87`；gfcode `worker-spawn` 有 `>= 18.11.87` 运行时门禁 | 动手前 `xmake b goldfish`                   |
| `demo/go/05_context_cancel.scm` 已失效 | 自 #1915 起 unbound-variable，无测试覆盖                                                                 | ~~P1 删除~~（已随 P1 删除）                 |

## 8. gfcode 影响与回归

P0 与 P1 均**不需要 gfcode 改代码**，也不需要上调 `gfproject.json` / `worker-spawn.scm` 的版本门禁（P0/P1 不引入 gfcode 依赖的新 API，只删它不用的东西）。

发版后建议在 gfcode 侧跑回归（只验证、不改代码）：

```bash
bin/gf test app/tests/gfcode/app/interactive/worker-spawn/
bin/gf test app/tests/gfcode/app/interactive/completion-jobs/
bin/gf test app/tests/gfcode/app/interactive/diff-worker/
bin/gf test app/tests/gfcode/app/interactive/bash/
bin/gf test code/tests/liii/pi/code/config/config-worker-registry-test.scm
bin/gf test code/tests/e2e/questionnaire
```

前提：本地已 `xmake b goldfish` 重建到 `>= 18.11.87`，否则会被 `worker-spawn` 的版本门禁直接挡住。

会逼 gfcode 改代码的情形（均属「gfcode 私有运行时」激进路线，建议单独立项）：削 `chan-recv!` / `chan-send!` 参数形式、改 `chan-try-recv!` default 协议、改 `select` clause 形状或返回值语义、改 `spawn-task` 签名或信封形状。

## 9. 相关文档

- `go-refactor-design.md`：原始设计（step 1–5），第 2 节冻结边界与第 7 节「不做的事」仍然有效。
- `go-api-inventory.md`：`da/1436/liii_go_refactor_01` 分支时点的下游依赖盘点快照，作为历史参考；当前使用量见本文 1.4。
- `gfcode-migration.md`：gfcode 迁移方案，已由 gfcode `577a1bdb` (#438) 执行完毕。
