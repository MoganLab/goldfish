# (liii psutil cpu-times) 模块函数分类索引

`(liii psutil cpu-times)` 定义进程 CPU 累计时间记录 cpu-times：
构造器、谓词与字段访问器。各字段单位为秒（inexact real）。

## 查看函数文档

```bash
gf doc liii/psutil/cpu-times
```

或者查看具体函数的文档和用例：

```bash
gf doc liii/psutil/cpu-times "cpu-times-user"
```

## 函数分类索引

### 一、记录构造与谓词
- `cpu-times` - 创建 CPU 时间记录
- `cpu-times?` - 判断对象是否为 cpu-times 记录

### 二、字段访问器
- `cpu-times-user` - 读取用户态累计 CPU 时间（秒）
- `cpu-times-system` - 读取内核态累计 CPU 时间（秒）
- `cpu-times-children-user` - 读取已回收子进程的用户态累计 CPU 时间（秒）
- `cpu-times-children-system` - 读取已回收子进程的内核态累计 CPU 时间（秒）