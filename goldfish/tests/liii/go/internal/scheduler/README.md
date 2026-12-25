# (liii go internal scheduler) 模块函数分类索引

`(liii go)` 的内部调度器实现库，包含 fiber 协程、context 与 worker 会话初始化钩子。
不期望用户直接 import；`(liii go)` 的公开 channel/worker API 在本库之上构建。

## 函数分类索引

### Context（完成通知）

- `make-context` / `make-timeout-context` - 创建可取消/超时自动完成的上下文
- `context?` / `context-done?` - 谓词与状态查询
- `context-cancel!` - 主动取消，唤醒所有等待者
- `context-channel` - 取出完成通知 channel

### Fiber（单会话内轻量协程）

- `spawn-fiber` - 创建协程并入就绪队列
- `fiber-yield!` - 主动让出执行权
- `fiber-scheduler-run!` - 启动调度器（全阻塞时报 deadlock 错误）
- `make-fiber-chan` / `fiber-chan?` - fiber 专用通道（无界缓冲）
- `fiber-send!` / `fiber-recv!` - 协程间收发

### 内部原语

- `%fiber-chan-send!` / `%fiber-chan-recv!` - 真 channel 的 fiber 版收发，供 `(liii go)` 的 `chan-send!` / `chan-recv!` 无 timeout 形态调用
- `%internal-make-chan` - 内部 channel 构造
- `%set-scheduler-idle-return!` - 关闭调度器空闲 park 策略
- `%run-worker-task` - worker 会话的任务执行入口
- `%drain-suspended!` - 消费 worker 会话中挂起的调度事件
