# (liii psutil process) 模块函数分类索引

`(liii psutil process)` 提供按 PID 查询进程信息的能力：
省略 pid 时查询当前进程，传入 pid 时查询任意进程。
本模块只读观测，进程的启动与控制见 `(liii subprocess)`。

## 查看函数文档

```bash
gf doc liii/psutil/process
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/process "process-name"
```

## 函数分类索引

### 一、进程身份与生命周期
- `pid-exists?` - 判断 pid 对应的进程是否存在（整数 pid 永不抛错）
- `process-name` - 查询进程名（不含目录）
- `process-exe` - 查询可执行文件路径
- `process-ppid` - 查询父进程号
- `process-create-time` - 查询进程创建时刻（Unix Epoch 秒数）
- `process-status` - 查询进程状态（running/sleeping/stopped/zombie/idle）

### 二、进程资源信息
- `process-memory-info` - 查询进程的内存信息，返回 memory-info 记录
- `process-num-threads` - 查询进程的线程数
