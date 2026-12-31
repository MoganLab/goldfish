# (liii go internal scheduler) 模块函数分类索引

`(liii go)` 的内部调度器实现库，包含 fiber 协程、真 channel 的协程挂起与 worker 会话初始化钩子。
不期望用户直接 import；`(liii go)` 的公开 channel/worker API 在本库之上构建。

## 函数分类索引

### Fiber（单会话内轻量协程）

- `spawn-fiber` - 创建协程并入就绪队列
- `fiber-yield!` - 主动让出执行权
- `fiber-scheduler-run!` - 启动调度器，运行至就绪队列耗尽且无真 channel 挂起时返回

### 内部原语

- `%go-active-worker-count` - 查询当前已创建的 worker 线程数（内部观测，不公开导出）
- `%fiber-chan-send!` / `%fiber-chan-recv!` - 真 channel 的 fiber 版收发，供 `(liii go)` 的 `chan-send!` / `chan-recv!` 无 timeout 形态调用
- `%fiber-chan-send-timeout!` / `%fiber-chan-recv-timeout!` - 带 timeout 的真 channel 协程版收发
- `%fiber-select` - 真 channel 的协程版 select 执行入口
- `%set-scheduler-idle-return!` - 关闭调度器空闲 park 策略
- `%fiber-can-suspend?` - 当前会话是否可安全协程级挂起（主会话 park 模式）
- `%ready-queue-empty?` - 当前就绪队列是否为空（worker 会话下决定带 timeout 的 chan 操作是挂起还是回退阻塞）
- `%run-worker-task` - worker 会话的任务执行入口
- `%drain-suspended!` - 消费 worker 会话中挂起的调度事件
