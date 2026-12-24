# (liii goldtest-cache-deps)

测试缓存的依赖解析与指令分析模块，负责按真实加载路径递归追踪 `.scm` 依赖、启动引导文件、`tests/resources/` 以及测试文件头部的 `@test-no-cache` / `@test-depends:` 指令。

## 接口列表

| 函数                       | 说明                                                                 |
| -------------------------- | -------------------------------------------------------------------- |
| `extract-file-imports`     | 提取 Scheme 源文件中的 `import` 库名列表                             |
| `resolve-import-path`      | 按真实加载路径将库名解析为 `.scm` 源文件路径                         |
| `find-test-dependencies`   | 递归收集测试文件、引导文件、`resources/` 及 `@test-depends` 全部依赖 |
| `test-no-cache-directive?` | 检测测试文件头部是否声明了 `; @test-no-cache`                        |

## 依赖解析机制

### 导入集解析

`%unwrap-import-set` 递归解包 R7RS 导入集修饰符 `only` / `except` / `prefix` /
`rename`，最终得到被修饰的库名。`%form-imported-libs` 从单条顶层 AST 提取
导入库名列表，递归处理 `define-library` 内部的子句。

### 导入解析与缓存

`extract-file-imports` 读取文件提取所有 `(import ...)` 库名，进程内按路径缓存
（`*imports-cache*`）。`resolve-import-path` 将库名映射为相对路径
（`<lib>/.../name.scm`），按搜索根顺序取首个存在的路径；搜索根由
`%search-roots` 给出，镜像 `src/goldfish.hpp` 的 load-path 顺序：

1. 当前文件所属板块根目录（如 `tools/pi/`、`demo/`，见 `%current-file-root`）
2. `%project-domain-search-roots` 给出的 domain 搜索根
3. `gfproject-get-gf-lib` 派生的语言库根（`/r7rs`、`/library`、`/bignum` 等）

解析结果进程内按 `(cur-root . lib-name)` 缓存（`*resolve-cache*`）。

### 引导文件

`%find-boot-files` 定位启动时隐式加载的 R7RS 引导文件 `r7rs/scheme/boot.scm`
与 `r7rs/scheme/syntax-rules.scm`，其依赖经 `%get-boot-deps` 递归收集并缓存
（`*boot-deps-cache*`），随每个测试的依赖一并计入指纹。

### resources 目录

`%find-resources-dir` 推导测试所属测试根下的 `resources/` 目录（如
`tests/resources`、`library/tests/resources`），其下全部普通文件由
`%collect-dir-files` 递归收集并缓存（`*resources-cache*`）。

### 缓存指令

`%read-header-lines` 读取文件头部最多 40 行（用于解析指令）：

- `; @test-no-cache`：`test-no-cache-directive?` 返回 `#t`，该测试不缓存。
- `; @test-depends: <path>`：`%extract-test-depends` 提取额外依赖文件或目录，
  目录会被 `%collect-dir-files` 递归收集。

### find-test-dependencies

综合递归解析测试文件、引导文件、`resources/` 及 `@test-depends` 全部依赖，
使用 `visited` 哈希表去重，最终按字母序返回。
