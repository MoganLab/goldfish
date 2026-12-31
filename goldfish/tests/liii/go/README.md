# (liii go) 模块函数分类索引

`(liii go)` 参考 Go 语言的 CSP 并发模型，为 Goldfish Scheme 提供多核并发能力：
每个后台 worker 线程独占一个 s7 解释器会话，线程间通过 channel 以深拷贝方式
传递数据，天然免疫数据竞争，无 GIL 瓶颈。

使用时导入：

```scheme
(import (liii go))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc liii/go "函数名"
```

或者在所有库中查找：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、Channel（通道，跨线程通信）

创建与谓词：

- `make-chan` - 创建通道，可指定缓冲容量（0 为无缓冲 rendezvous）
- `chan?` - 判断是否为通道

收发：

- `chan-send!` - 发送值（可选超时毫秒数；在 worker/fiber 调度上下文中超时等待同样挂起协程）
- `chan-recv!` - 接收值（可选超时与默认值；关闭且读空返回 eof-object；超时等待同样支持协程级挂起）
- `chan-try-send!` / `chan-try-recv!` - 非阻塞收发

生命周期：

- `chan-close!` - 关闭通道（幂等，唤醒所有等待者）
- `chan-closed?` - 查询关闭状态

多路复用：

- `select` - 等待多个通道操作中第一个就绪者，支持 timeout 与 else 分支。
  一次 `select` 至多提交一个分支（未命中的分支不产生收发副作用），
  同一 `select` 的发送与接收分支不会在同一个无缓冲通道上自配对；
  探测与等待登记在按地址排序的多通道锁临界区内原子完成，不会丢失唤醒
  （close、投递或超时在窗口内到达均能被正确处理）。
  在 worker 任务或 fiber 调度器上下文中，带 timeout 与无 timeout 的 `select`
  在未命中分支时挂起当前协程而非阻塞物理 worker 线程，让同一会话的其他任务继续执行；
  超时与正常交付通过共享原子状态机裁决，至多有一个分支生效。

### 二、并发任务

推荐接口：

- `go` - 将代码调度到后台 worker 线程池并发执行（fire-and-forget）
- `spawn-task` - 将 `(apply f args)` 投递到后台 worker，结果按任务结果协议回传
- `spawn-task/source` - spawn-task 的源码级变体，自由变量在调用方给定的捕获环境中解析
- `task-result-ok?` / `task-result-error?` - 任务结果信封谓词
- `task-result-value` / `task-result-error-tag` / `task-result-error-args` - 结果访问器
- `task-result-recv!` - 接收并拆包结果 channel，任务出错时重抛原异常；若结果 channel 已关闭且无未消费信封（收到 eof-object），抛出明确的 value-error 指出未收到结果
- `go-worker-count` - 查询 worker 线程池配置上限（等于硬件核心数）

源码运输限制与报错：

- `go` 与 `spawn-task` 通过 `procedure-source` 提取目标过程源码在 worker 会话执行，
  不递归运输目标函数外部引用的用户辅助函数；`go` 不捕获词法自由变量，所有外部值必须作为实参显式传入。
- 实参必须可序列化（数字、字符串、符号、列表、vector、bytevector、let、channel 等，不支持过程/闭包/宏）。
  `go` / `spawn-task` / `spawn-task/source` 在 spawn 时预检过程、宏、syntax 与未定义值（含嵌套在 pair/vector 内的情况），
  抛出 `type-error`，消息中指明参数序号、形参名（可得时）与原因。
- `spawn-task` / `spawn-task/source` 自动捕获主会话环境可见的可序列化自由变量；
  过程等不可序列化的自由变量会被丢弃。若 worker 执行时因此报 `unbound-variable`
  （且该符号在 worker 会话未定义），错误信封的 `args` 首元素改写为说明该符号在主会话不可序列化、
  未被运输及修复建议的消息（附带符号名、原因与原错误参数列表）。
  结果信封形状仍为 `(ok value)` / `(error tag args)`，`tag` 仍为 `unbound-variable`。
- `spawn-task` / `spawn-task/source` 捕获的自由变量在 worker 中仅作用于用户过程调用。
  即使捕获了 `list`、`chan-send!`、`catch`、`assq` 等同名变量，也不会遮蔽信封封装、投递和错误富化代码。
  若结果 channel 已关闭或 worker 发送失败，调用方仍可能收不到结果。需要限制等待时间时，
  请使用 `(task-result-recv! ch timeout-ms)`。

### 三、内部库（不属于公开 API）

- `(liii go internal channel)` - channel 构造与生命周期原语
- `(liii go internal scheduler)` - fiber 协程、真 channel 协程挂起与 worker 会话初始化钩子

以下符号仅由 `(liii go internal scheduler)` 提供，供 C++ worker\_loop 初始化使用，
不从 `(liii go)` 公开入口导出：

- `%set-scheduler-idle-return!` / `%run-worker-task` / `%drain-suspended!`
