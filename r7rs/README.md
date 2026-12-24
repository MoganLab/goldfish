# r7rs — R7RS-small 库实现

`r7rs/` 维护 R7RS-small 所定义的 `(scheme ...)` 系列库实现与一致性测试。

## 底座文件

以下两个文件不是 R7RS-small 定义的库，而是 `(scheme ...)` 系列库赖以构建的底座：它们只依赖 s7 内建原语，不反向依赖 `goldfish/`。

### `r7rs/scheme/boot.scm` — 自举入口与环境初始化

本文件在 R7RS 模式（`--mode=r7rs`、`--mode=r7rs+bignum`、`--mode=liii+bignum` 等）启动时加载，`--mode=s7` 不加载本文件（保持纯 s7 默认行为）。

#### symbol-quote?

```scheme
(set! (*s7* 'symbol-quote?) #t)
```

[1292] 开启 s7 的 `symbol-quote?`：reader 将 `'x` 读为 `(quote x)` 而非 `(#_quote x)`，对齐 R7RS/Chez 行为；此后所有代码只需处理 `(quote x)` 形式。

#### #; datum comment reader

注册 R7RS `#;<datum>` reader，读取并丢弃一个 datum。配合 `s7_scheme_read.c` 中 `string_read_sharp` / `file_read_name_or_sharp` 对 `;` 的单字符分隔，reader 收到的 name 恒为 `";"`，其后 datum 留在端口由 `(read)` 消费。返回 `(values)` 表示该 sharp 常量无值，`read_sharp_const` 据此继续读下一个 token。

- `--mode=s7` 不加载本文件，纯 s7 下 `#;` 不可用（与原行为一致）。
- R7RS 7.1.1：被跳过的 datum 必须是完整的合法 datum，其后无 datum（端口耗尽返回 `#<eof>`）时为 read-error。

#### 堆增长策略调优

[1147] 对 s7 的 GC 堆增长参数进行调优：

1. `gc-resize-heap-fraction` 默认 0.8，即堆占用超过 20% 就翻倍，且堆只增不减；大量库 import 的瞬时峰值会把堆推到数倍于活跃集的大小，RSS 虚高且不归还 OS。调低为 0.15（占用超过 85% 才扩容），实测 gf pi 的 252 库加载链主会话 RSS 60MB -> 37MB、go worker 增量 47MB -> 21MB。
2. `gc-resize-heap-by-4-fraction` 默认 0.67，空闲紧张时一次扩容 4 倍，峰值越界时堆会从 12MB 直接跳到 49MB；调低为 0.01 后扩容实际上总是翻倍，最坏 24MB，行为可预期（s7 要求该值大于 0，无法置 0）。

go worker 会话同样加载本文件，主/worker 会话统一生效。

#### UTF-8 码点编解码原语

`(scheme ...)` 系列库只承载 R7RS-small 定义的内容，而 UTF-8 码点编解码属于语言底层的字节设施，因此放在自举入口这一层，供 `(scheme char)` 等 R7RS 库使用，避免 R7RS 库反向依赖标准库 `(liii unicode)`。

实现只使用 s7 内建的 rootlet 原语（`logior`/`logand`/`ash`/`byte-vector` 等），不依赖任何 `(liii ...)` 或 `(srfi ...)` 库。

本文件的符号位于 rootlet，`(scheme ...)` 库可以直接使用（与 `syntax-rules.scm` 提供的 `syntax-rules` / `define-syntax` 同一惯例）。

提供 `codepoint->utf8`、`utf8->codepoint-at` 等原语，以及 R7RS 6.11 的 `<error-object>` 记录类型与 `file-exists?`、`delete-file` 等基础过程。

### `r7rs/scheme/syntax-rules.scm` — 卫生宏展开器

提供 `syntax-rules` / `define-syntax` 宏系统，符号同样位于 rootlet，供 `(scheme ...)` 库直接使用。
