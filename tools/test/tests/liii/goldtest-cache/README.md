# (liii goldtest-cache) 模块函数分类索引

`gf test` 的 tools 目录测试缓存：借鉴 Pants ProcessCacheScope.SUCCESSFUL 模型，
Action Cache Key 由解释器二进制哈希、测试文件哈希、tools 内部递归依赖哈希与
执行参数联合构成；仅缓存成功（exit-code=0）的测试结果。

使用时导入：

```scheme
(import (liii goldtest-cache))
```

## 常见用法示例

```scheme
;; 示例1：判断测试文件是否启用缓存（仅 tools/ 目录启用）
(tools-test-path? "tools/pi/tests/liii/pi/main-test.scm")  ; => #t

;; 示例2：递归解析测试文件依赖的 tools 内部源文件
(find-tools-dependencies "tests/liii/pi/code/cli/run-pi-test.scm")

;; 示例3：计算 Action Cache Key
(test-action-key "tests/liii/pi/code/cli/run-pi-test.scm" "-m r7rs -I tools/pi")

;; 示例4：缓存读写（exit-code 为 0 时才持久化）
(test-cache-record! (test-cache-path (test-action-key tf)) 0)
```

## 函数分类

### 作用域判定

- `tools-test-path?` - 判断测试路径是否属于 tools/ 目录

### 依赖解析与指纹

- `extract-file-imports` - 从源文件提取 (import ...) 库名列表
- `resolve-tool-import-path` - 将库名解析为 tools 内部源文件路径
- `find-tools-dependencies` - 递归收集 tools 内部依赖并按字母序排列
- `compute-tools-deps-hash` - 对依赖文件内容计算串联指纹
- `compute-test-action-key` - 纯函数：四因子联合计算 Cache Key
- `test-action-key` - 综合计算单测试文件的 Action Key

### 缓存读写

- `test-cache-base-dir` - 缓存根目录（\~/.cache/goldfish/test/<version>/）
- `test-cache-path` - 由 Key 计算分片缓存文件路径
- `test-cache-hit?` - 检查缓存是否命中
- `test-cache-touch!` - 创建缓存条目（空文件）
- `test-cache-record!` - 按退出码记录缓存（失败绝不缓存）
- `test-cache-clear!` - 清空测试缓存目录

## Cache Key 组成

`compute-test-action-key` 是纯函数，按四因子拼接后取 SHA-256：

1. **bin-hash**：`executable` 文件内容的 SHA-256（进程内缓存，见 `%get-bin-hash`）。
2. **test-file-hash**：`<规范路径>:<文件内容SHA-256>`。规范路径由
   `%canonical-test-id` 将相对路径转为 `cwd` 下的绝对路径，防止不同项目间
   同名相对路径碰撞。
3. **tools-deps-hash**：对 `find-test-dependencies` 返回的全部依赖文件内容
   计算确定性串联指纹（每行 `<path>=<sha256>\n`），见 `compute-tools-deps-hash`；
   单文件哈希按路径进程内缓存（`%cached-file-sha256`）。
4. **argv-flags**：执行参数标志（`-m`、`-I` 等 domain 执行参数）。

## 缓存策略

- 缓存根目录：`~/.cache/goldfish/test/<version>/`（`test-cache-base-dir`）。
- 分片路径：`<base-dir>/<前2位hash>/<剩余62位hash>`（`test-cache-path`）。
- 仅 `exit-code == 0` 时持久化（`test-cache-record!`）；失败时若存在旧缓存条目
  则删除，绝不缓存失败结果。
- 命中判定基于空文件存在性（`test-cache-hit?`）。
