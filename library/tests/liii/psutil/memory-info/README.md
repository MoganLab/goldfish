# (liii psutil memory-info) 模块函数分类索引

`(liii psutil memory-info)` 定义进程内存信息记录 memory-info，
提供构造器、谓词与字段访问器，供 `(liii psutil)` 的 `process-memory-info` 使用。

## 查看函数文档

```bash
gf doc liii/psutil/memory-info
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/memory-info "memory-info"
```

## 函数分类索引

### 一、构造与谓词
- `memory-info` - 创建内存信息记录（第三字段 proportional-set-memory-size 默认 #f）
- `memory-info?` - 判断对象是否为 memory-info 记录

### 二、字段访问器
- `memory-info-resident-set-memory-size` - 读取驻留物理内存字节数
- `memory-info-virtual-memory-size` - 读取虚拟内存字节数
- `memory-info-proportional-set-memory-size` - 读取按比例分摊的物理内存字节数（不可得时为 #f）
