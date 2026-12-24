# (liii goldtest) 模块函数分类索引

`gf test` 子命令在 Scheme 层的实现入口：解析测试参数、筛选目标文件、
执行测试并汇总结果。

使用时导入：

```scheme
(import (liii goldtest))
```

## 常见用法示例

```scheme
;; 示例1：解析 gf test 命令行参数
(parse-test-args '("bin/gf" "test" "json"))

;; 示例2：按模式过滤测试文件
(filter-test-files '("tests/liii/json-test.scm" "tests/liii/list-test.scm")
  'pattern
  "json"
) ;filter-test-files
;; => '("tests/liii/json-test.scm")

;; 示例3：查找整个 tests 目录中的测试文件
(find-test-files "tests/liii")
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc "函数名"
```

或者指定库名：

```bash
gf doc liii/goldtest "函数名"
```

## 函数分类索引

### 一、参数解析

- `parse-test-args` - 解析测试命令参数

### 二、测试发现与过滤

- `filter-test-files` - 按模式过滤测试文件列表
- `find-test-files` - 递归查找测试文件

### 三、执行与入口

- `run-goldtest` - 执行测试主流程
- `main` - 命令行入口

## 执行流程

`run-goldtest` 的执行顺序：

1. 解析原始参数，必要时切换到 `tests/` 所在的父目录。
2. 计算 `--all` / `--changed-since` / `-j` / `--force` / `--clear-cache` /
   `--verbose` 等选项。
3. 若 `--clear-cache`，清空测试缓存目录后输出提示。
4. 按路由结果（非 main 分支默认 `--changed-since=main`）确定 `final-since` 与
   `need-run-all`，再聚合全部 domain 的测试文件并筛选。
5. 单个测试文件目标（`arg-type` 为 `file`）会自动绕过缓存读取、每次真实执行，
   成功后仍写缓存以供后续批量运行命中。
6. 调用 `execute-tests`：`jobs > 1` 走并行，否则串行折叠；最终由 `display-summary`
   输出统计并按失败数退出（非零返回 `-1`）。
