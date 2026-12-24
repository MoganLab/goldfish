# (liii goldtest-runner-report) 模块函数分类索引

`gf test` 的测试报告渲染：失败日志回显、失败行打印、捕获输出尾部转储与
Summary 汇总统计（含 cached 命中数展示）。

使用时导入：

```scheme
(import (liii goldtest-runner-report))
```

## 常见用法示例

```scheme
;; 示例1：汇总测试结果并返回失败数
(define failed (display-summary (list (cons "a.scm" 0) (cons "b.scm" 1))))

;; 示例2：统计并行结果中的缓存命中数
(%count-cached-results (list (list "a.scm" 0 "cached")))
```

## 函数分类

### 缓存命中统计

- `cached-count-bump!` - 缓存命中计数自增
- `cached-count-reset!` - 缓存命中计数清零
- `%count-cached-results` - 从结果列表统计缓存命中数

### 汇总与清单

- `display-summary` - 输出 Summary 统计（含 cached 计数），返回失败数
- `failed-test-files` - 提取失败测试文件列表

### 失败诊断渲染

- `display-fail-log` - 回显失败日志文件内容
- `cleanup-log` - 删除临时日志文件
- `%report-test-failure` - 打印单文件失败行与捕获输出尾部
- `%dump-captured-tail` - 打印捕获文本的末尾若干行（verbose 时不截断并提示重跑命令）

### 进度与任务构造（内部原语，无独立单测）

- `%progress-prefix` - 并行模式单文件进度前缀
- `%print-progress-marker` - 打印并刷新单文件进度标记
- `%build-indexed-vec` - 构造索引化任务向量

## 设计要点

### worker 会话约束

`%report-test-failure` 会经 `(liii par)` 跨 `(liii go)` worker 会话执行，
其自由符号必须是本库或主库导出绑定。`%dump-captured-tail`、
`%progress-prefix`、`%build-indexed-vec` 等内部原语同样导出以便 worker
会话可见。

### 缓存命中统计

`*cached-count*` 为主会话使用；worker 侧命中数经结果列表携带的 `"cached"`
标记由 `%count-cached-results` 统计后，主会话统一累计。`display-summary`
逐文件结果已在运行时即时打印，此处只输出统计与失败清单。

### 失败诊断渲染

`%report-test-failure` 打印单文件失败行与捕获输出尾部：

- 退出码 `-1` 表示已确认的执行超时（被强杀），报为 `timeout Ns, killed`。
- 退出码 `-2` 为子进程启动失败（C++ 层在 stderr 给出原因），报为
  `spawn failed`，不得误报为超时。
- 其它退出码报为 `exit-code=<n>`。

`%dump-captured-tail` 打印捕获文本的末尾若干行：默认只显示末尾 20 行；
`verbose?` 为 `#t` 时不截断。发生截断且提供 rerun 命令时，提示可复制重跑以
查看完整输出。

### 重跑命令生成

`%test-rerun-line` 生成可复制重跑命令：`gf test -V <项目根相对路径>`，
构造失败时回退 `#f`。`%rerun-test-path` 推导 cwd 相对 project-root 的域目录
加 tests 下相对路径，无法推导时回退原始 test-file。

`%shorten-home` 将路径中的家目录前缀压缩为 `~`（便于复制命令行，不使用
`$` 变量）；`%runnable-line` 生成 `cd <cwd> && <cmd>` 单行命令。
