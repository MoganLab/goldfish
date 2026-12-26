# S7 模块拆分工具与性能守护

本目录提供将 `src/s7.c` 函数族迁移到独立翻译单元（`.c`）的通用脚本，以及“同机 A/B ±5%”性能守护流程。所有脚本均使用 Node.js 执行（Windows、Linux、macOS 通用），不引入额外依赖。

## 1. 抽取顶层函数族到新模块

```bash
node tools/s7-split/split_module.js <repoRoot> <targetRelPath> <nameRegex> '<optionsJson>'
```

示例：

```bash
node tools/s7-split/split_module.js . src/s7_starlet.c "^(sl_|starlet|make_starlet|init_starlet|s7_starlet)" '{"tag":"starlet (*s7* let)","xmakeAnchor":"    add_files (\"src/s7_object_let.c\", {languages = \"c11\"})"}'
```

脚本行为：

1. 扫描源文件（默认 `src/s7.c`，可用 `optionsJson.sourceRelPath` 覆盖）中列 0 起始的顶层 C 函数定义（支持多行签名、`static`/`Inline`/`no_return`、花括号配对，忽略字符串/注释中的括号）。
2. 匹配正则且唯一（若同名函数在不同 `#if` 分支出现多次会报错退出，避免误合并条件分支函数体）。
3. 将函数块整体迁移到 `targetRelPath`，去掉定义行的 `static`；在源文件中留下 `/* fn moved to ... */` 注释并清理同名旧 `static` 前置声明。
4. 生成 `src/<targetBase>.h`（内部接口，声明迁移后的非 static 原型），在源文件 include 区引入该头。
5. 在 `xmake.lua` 的 `optionsJson.xmakeAnchor` 行之后插入 `add_files("src/xxx.c", {languages = "c11"})`（默认锚点为 `src/s7.c` 所在行）。

**注意**：改完 `xmake.lua` 后必须重新 `xmake config --yes`，否则 xmake 不会编译新文件导致链接报 `LNK2019` / `undefined reference`。

## 2. 跨 TU 声明补齐与隐式声明检查

```bash
node tools/s7-split/check_tu.js <repoRoot> <targetRelPath> [headerRelPath] [extraSearchPaths...]
```

用 `clang -std=c11 -Werror=implicit-function-declaration -fsyntax-only` 迭代检查新 TU：
- 未声明的函数调用：在 `extraSearchPaths`（默认 `src/s7.c`）中找到定义，必要时去掉定义处的 `static` 并同步去掉源文件中旧的 `static` 原型，把原型追加到 `headerRelPath` 末尾 `#endif` 前。
- 未声明的全局变量：在 `src/s7.c` 中定位定义并生成 `extern` 声明追加到 `headerRelPath`。

**注意**：clang 只能发现函数调用，不能发现纯函数指针赋值（如 `p.f = my_fn;`）产生的未声明符号；若链接报 `undefined reference` 缺这类符号名（GCC 日志搜 `undefined reference` 或 `LNK2019`），需在源文件中去掉对应定义处的 `static` 并在模块头中补原型。

## 3. 热路径与地址比较函数的约束

- 被 evaluator / `do` / `sort!` 等处用 `==` 比较函数地址的函数：必须保持单一定义、原名、不加 wrapper，直接导出（去 `static`）原函数。
- 热路径每帧调用的 `static` 小 helper：优先与调用方一起迁移到同一 TU 保持 `static`，避免拆成跨 TU 真实函数调用导致性能回退。

## 4. 同机性能守护流程（±5%）

1. 保留未修改基线构建的二进制（如主工作区的 `bin/gf.exe`，基线仓路径 A）；在待测 worktree 构建候选二进制（路径 B）。**必须使用同一份基准脚本、同一台机器同时刻交替测量**，不要拿历史绝对秒数直接比较。
2. 运行守护对比脚本（默认跑 `bench/s7-optimizer.scm` 与 `bench/s7-split-bench.scm`，也可在参数末尾指定自定义脚本路径）：

   ```bash
   node bench/compare_bench.js <baseline-gf> <candidate-gf> [rounds=5] [thresholdPct=5]
   ```

   每轮交替执行 baseline 与 candidate，按 label 汇总中位数；任何指标比基线慢超过 `thresholdPct`（默认 5%）即返回非零退出码。
3. `bench/s7-split-bench.scm` 额外覆盖优化器基线未包含的核心模块场景：
   - `gc-pressure`：短生命周期 cons/列表分配与 GC 清扫压力；
   - `string-port`：字符串输入输出端口读写与行读取；
   - `numeric-loop`：整数乘除/余数数值循环；
   - `closure-apply`：闭包 `apply`、`for-each` 调用开销；
   - `list-traversal`：`list-ref` 与 `length` 列表遍历；
   - `hash-table`：哈希表 `hash-table-ref` / `hash-table-set!` 读写。
4. 每个拆分 PR 提交前运行针对性测试：`bin/gf test goldfish/tests/liii/s7/`、`bin/gf test goldfish/tests/goldfish/scheme/`、`bin/gf test r7rs/tests/scheme/base/`，以及本次模块对应的边界测试。
