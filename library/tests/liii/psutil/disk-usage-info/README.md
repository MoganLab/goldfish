# (liii psutil disk-usage-info) 模块函数分类索引

`(liii psutil disk-usage-info)` 定义磁盘使用信息记录 disk-usage-info，
提供构造器、谓词与字段访问器，供 `(liii psutil)` 的 `disk-usage` 使用。

## 查看函数文档

```bash
gf doc liii/psutil/disk-usage-info
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/disk-usage-info "disk-usage-info"
```

## 函数分类索引

### 一、构造与谓词

- `disk-usage-info` - 创建磁盘使用信息记录（percent 默认 #f）
- `disk-usage-info?` - 判断对象是否为 disk-usage-info 记录

### 二、字段访问器

- `disk-usage-info-total` - 读取磁盘总字节数
- `disk-usage-info-used` - 读取已用磁盘字节数
- `disk-usage-info-free` - 读取空闲磁盘字节数
- `disk-usage-info-percent` - 读取占用百分比（0–100）
