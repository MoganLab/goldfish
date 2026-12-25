# (liii go internal channel) 模块函数分类索引

channel 基础构造与生命周期原语，供 `(liii go)` 与 `(liii go internal scheduler)` 共享，
避免 glue 在多个 define-library 中重复封装。不期望用户直接 import。

## 函数分类索引

- `make-chan` - 创建通道，可指定缓冲容量（0 为无缓冲 rendezvous）
- `chan?` - 判断是否为通道
- `chan-close!` - 关闭通道（幂等，唤醒所有等待者）
- `chan-closed?` - 查询关闭状态
