# (liii psutil) 模块函数分类索引

`(liii psutil)` 提供按 PID 只读观测进程与查询系统启动时刻的能力，适合进程监控、资源统计与系统探针场景。
进程的启动与控制由 `(liii subprocess)` 负责，本模块不提供 terminate/kill。

子模块：

- `(liii psutil cpu-times)` - cpu-times 记录定义（构造器、谓词与字段访问器）
- `(liii psutil memory-info)` - memory-info 记录定义（构造器、谓词与字段访问器）
- `(liii psutil process)` - 按 PID 的进程查询函数与 process-info 聚合记录
- `(liii psutil virtual-memory-info)` - virtual-memory-info 记录定义
- `(liii psutil swap-memory-info)` - swap-memory-info 记录定义
- `(liii psutil disk-usage-info)` - disk-usage-info 记录定义
- `(liii psutil system)` - 系统级观测：启动时刻、CPU 核数与占用率、内存与交换分区、磁盘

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
- `process-cmdline` - 查询进程命令行参数列表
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

### 四、memory-info 记录

- `memory-info` - 创建内存信息记录
- `memory-info?` - 判断对象是否为 memory-info 记录
- `memory-info-resident-set-memory-size` - 读取驻留物理内存字节数
- `memory-info-virtual-memory-size` - 读取虚拟内存字节数
- `memory-info-proportional-set-memory-size` - 读取按比例分摊的物理内存字节数
- `memory-info-shared-memory-size` - 读取共享内存字节数
- `memory-info-private-memory-size` - 读取私有内存字节数

### 五、cpu-times 记录

- `cpu-times` - 创建 CPU 时间记录
- `cpu-times?` - 判断对象是否为 cpu-times 记录
- `cpu-times-user` - 读取用户态累计 CPU 时间（秒）
- `cpu-times-system` - 读取内核态累计 CPU 时间（秒）
- `cpu-times-children-user` - 读取已回收子进程的用户态累计 CPU 时间（秒）
- `cpu-times-children-system` - 读取已回收子进程的内核态累计 CPU 时间（秒）

### 六、系统信息

- `boot-time` - 获取系统启动时刻（Unix Epoch 秒数）
- `cpu-count` - 获取系统逻辑 CPU 核数（不可得返回 #f）
- `cpu-percent` - 查询系统级 CPU 占用百分比（首次返回 0.0）
- `virtual-memory` - 查询物理内存信息，返回 virtual-memory-info 记录
- `swap-memory` - 查询交换分区信息，返回 swap-memory-info 记录
- `disk-usage` - 查询指定路径所在磁盘的使用信息，返回 disk-usage-info 记录

### 七、virtual-memory-info 记录

- `virtual-memory-info` - 创建物理内存信息记录
- `virtual-memory-info?` - 判断对象是否为 virtual-memory-info 记录
- `virtual-memory-info-total` - 读取物理内存总字节数
- `virtual-memory-info-available` - 读取可用物理内存字节数
- `virtual-memory-info-used` - 读取已用物理内存字节数
- `virtual-memory-info-free` - 读取空闲物理内存字节数
- `virtual-memory-info-percent` - 读取占用百分比（0–100）

### 八、swap-memory-info 记录

- `swap-memory-info` - 创建交换分区信息记录
- `swap-memory-info?` - 判断对象是否为 swap-memory-info 记录
- `swap-memory-info-total` - 读取交换分区总字节数
- `swap-memory-info-used` - 读取已用交换分区字节数
- `swap-memory-info-free` - 读取空闲交换分区字节数
- `swap-memory-info-percent` - 读取占用百分比（0–100）
- `swap-memory-info-sin` - 读取自启动以来累计换入字节数
- `swap-memory-info-sout` - 读取自启动以来累计换出字节数

### 九、disk-usage-info 记录

- `disk-usage-info` - 创建磁盘使用信息记录
- `disk-usage-info?` - 判断对象是否为 disk-usage-info 记录
- `disk-usage-info-total` - 读取磁盘总字节数
- `disk-usage-info-used` - 读取已用磁盘字节数
- `disk-usage-info-free` - 读取空闲磁盘字节数
- `disk-usage-info-percent` - 读取占用百分比（0–100）
