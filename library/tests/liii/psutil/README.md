# (liii psutil) 模块函数分类索引

`(liii psutil)` 提供按 PID 只读观测进程与查询系统启动时刻的能力，适合进程监控、资源统计与系统探针场景。
进程的启动与控制由 `(liii subprocess)` 负责，本模块不提供 terminate/kill。

子模块：
- `(liii psutil memory-info)` - memory-info 记录定义（构造器、谓词与字段访问器）
- `(liii psutil process)` - 按 PID 的进程查询函数

## 查看函数文档

```bash
gf doc liii/psutil
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil "process-memory-info"
```

## 函数分类索引

### 一、进程身份与生命周期
- `pid-exists?` - 判断 pid 对应的进程是否存在（整数 pid 永不抛错）
- `process-name` - 查询进程名
- `process-exe` - 查询可执行文件路径
- `process-ppid` - 查询父进程号
- `process-create-time` - 查询进程创建时刻（Unix Epoch 秒数）
- `process-status` - 查询进程状态（running/sleeping/stopped/zombie/idle）

### 二、进程内存信息
- `process-memory-info` - 查询进程的内存信息，返回 memory-info 记录
- `memory-info?` - 判断对象是否为 memory-info 记录
- `memory-info-resident-set-memory-size` - 读取驻留物理内存字节数
- `memory-info-virtual-memory-size` - 读取虚拟内存字节数
- `memory-info-proportional-set-memory-size` - 读取按比例分摊的物理内存字节数

### 三、进程线程信息
- `process-num-threads` - 查询进程的线程数

### 四、系统信息
- `boot-time` - 获取系统启动时刻（Unix Epoch 秒数）
