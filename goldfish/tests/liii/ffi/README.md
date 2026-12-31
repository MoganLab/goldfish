# (liii ffi) 模块函数分类索引

`(liii ffi)` 提供与外部函数接口（FFI）、C 对象与 C 指针相关的底层原语导出，
供需要直接与 C 互操作对象打交道的场景使用。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
gf doc "函数名"
```
或者指定库名：
```bash
gf doc liii/ffi "函数名"
```

## 函数分类索引

### 一、C 对象
- `c-object?` - 判断对象是否为 C 对象（c-object）
- `c-object-type` - 返回 C 对象（c-object）的类型标签

### 二、C 指针
- `c-pointer` - 由整数地址构造 C 指针（c-pointer），可附带类型、附加信息与弱引用字段
- `c-pointer?` - 判断对象是否为 C 指针（c-pointer），可附带类型标记判断
- `c-pointer-type` - 返回 C 指针的类型标记字段
- `c-pointer-info` - 返回 C 指针的附加信息字段
- `c-pointer->list` - 将 C 指针转换为 `(地址 类型标记 附加信息)` 列表
