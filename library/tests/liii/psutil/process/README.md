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
- `process-cpu-times` - 查询进程的 CPU 累计时间，返回 cpu-times 记录
- `process-cpu-percent` - 查询进程两次采样之间的 CPU 占用百分比
- `process-children` - 查询进程的直接子进程 pid 列表

### 三、进程信息聚合
- `process-info` - 一次性采集进程信息聚合快照，返回 process-info 记录
- `process-info?` - 判断对象是否为 process-info 记录
- `process-info-pid` - 读取聚合记录中的进程号
- `process-info-name` - 读取聚合记录中的进程名
- `process-info-exe` - 读取聚合记录中的可执行文件路径
- `process-info-ppid` - 读取聚合记录中的父进程号
- `process-info-create-time` - 读取聚合记录中的进程创建时刻
- `process-info-status` - 读取聚合记录中的进程状态
- `process-info-cpu-times` - 读取聚合记录中的 cpu-times 记录
- `process-info-memory-info` - 读取聚合记录中的 memory-info 记录
- `process-info-num-threads` - 读取聚合记录中的线程数
