# (liii psutil swap-memory-info) 模块函数分类索引

`(liii psutil swap-memory-info)` 定义系统交换分区信息记录 swap-memory-info，
提供构造器、谓词与字段访问器，供 `(liii psutil)` 的 `swap-memory` 使用。

## 查看函数文档

```bash
gf doc liii/psutil/swap-memory-info
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/swap-memory-info "swap-memory-info"
```

## 函数分类索引

### 一、构造与谓词

- `swap-memory-info` - 创建交换分区信息记录（percent/sin/sout 默认 #f）
- `swap-memory-info?` - 判断对象是否为 swap-memory-info 记录

### 二、字段访问器

- `swap-memory-info-total` - 读取交换分区总字节数
- `swap-memory-info-used` - 读取已用交换分区字节数
- `swap-memory-info-free` - 读取空闲交换分区字节数
- `swap-memory-info-percent` - 读取占用百分比（0–100）
- `swap-memory-info-sin` - 读取自启动以来累计换入字节数
- `swap-memory-info-sout` - 读取自启动以来累计换出字节数
