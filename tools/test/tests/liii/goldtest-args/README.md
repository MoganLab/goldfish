# (liii goldtest-args) 模块函数分类索引

gf test 命令行参数解析。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `make-test-arg-parser`
- `classify-test-arg`
- `parse-test-args`
- `parse-test-changed-since`
- `parse-test-jobs`
- `parse-test-all`
- `parse-test-force`
- `parse-test-clear-cache`
- `parse-test-verbose`
- `test-help-requested?`
- `show-help`
- `split-tests-target`
- `check-and-switch-to-target`

## `-j` / `--jobs` 语义

`jobs` 参数默认 `0.7`，按 CPU 核数 70% 取并发，向下取整，至少 1：

| 取值                          | 含义                                             |
| ----------------------------- | ------------------------------------------------ |
| 未指定                        | 按 CPU 核数 0.7 比例，向下取整，至少 1（默认值） |
| `0`                           | 等于 CPU 核数（1:1 占满）                        |
| `(0, 1)` 小数                 | 按 CPU 核数的比例取值，向下取整，至少 1          |
| `>= 1` 整数                   | 直接作为并发数                                   |
| 其它（负数、`>= 1` 的小数等） | `value-error`                                    |

默认 0.7 的取值：3 核取 2、16 核取 11，既不在低核机器上挤兑子进程创建，
也不在高核机器上过度并发。
