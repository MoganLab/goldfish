# (liii psutil virtual-memory-info) 模块函数分类索引

`(liii psutil virtual-memory-info)` 定义系统物理内存信息记录 virtual-memory-info，
提供构造器、谓词与字段访问器，供 `(liii psutil)` 的 `virtual-memory` 使用。

## 查看函数文档

```bash
gf doc liii/psutil/virtual-memory-info
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/virtual-memory-info "virtual-memory-info"
```

## 函数分类索引

### 一、构造与谓词

- `virtual-memory-info` - 创建物理内存信息记录（percent 默认 #f）
- `virtual-memory-info?` - 判断对象是否为 virtual-memory-info 记录

### 二、字段访问器

- `virtual-memory-info-total` - 读取物理内存总字节数
- `virtual-memory-info-available` - 读取可用物理内存字节数
- `virtual-memory-info-used` - 读取已用物理内存字节数
- `virtual-memory-info-free` - 读取空闲物理内存字节数
- `virtual-memory-info-percent` - 读取占用百分比（0–100）
