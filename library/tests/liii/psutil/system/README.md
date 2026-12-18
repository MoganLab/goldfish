# (liii psutil system) 模块函数分类索引

`(liii psutil system)` 提供系统级观测：启动时刻、CPU 核数与占用率、
物理内存与交换分区信息。

## 查看函数文档

```bash
gf doc liii/psutil/system
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/system "cpu-percent"
```

## 函数分类索引

### 一、系统启动时刻

- `boot-time` - 获取系统启动时刻（Unix Epoch 秒数）

### 二、CPU

- `cpu-count` - 获取系统逻辑 CPU 核数（不可得返回 #f）
- `cpu-percent` - 查询系统级 CPU 占用百分比（首次返回 0.0）

### 三、内存与磁盘

- `virtual-memory` - 查询物理内存信息，返回 virtual-memory-info 记录
- `swap-memory` - 查询交换分区信息，返回 swap-memory-info 记录
- `disk-usage` - 查询指定路径所在磁盘的使用信息，返回 disk-usage-info 记录
