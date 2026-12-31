# (liii iterator) 模块函数分类索引

`(liii iterator)` 提供 S7 原生迭代器相关接口。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
gf doc "函数名"
```
或者指定库名：
```bash
gf doc liii/iterator "函数名"
```

## 函数分类索引

- `iterator?` - 判断对象是否为迭代器
- `iterate` - 返回迭代器的下一个元素，耗尽后返回 `eof-object`
- `make-iterator` - 为序列创建迭代器
- `iterator-at-end?` - 判断迭代器是否已到达末尾
- `iterator-sequence` - 返回迭代器正在遍历的原始序列对象
