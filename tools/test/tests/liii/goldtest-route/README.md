# (liii goldtest-route) 模块函数分类索引

gf test 目标路由：非 main 分支下默认按 `--changed-since=main` 运行变更测试；
通过 `git rev-parse --abbrev-ref HEAD` 读取当前分支，`git branch --list`
判断分支是否存在。

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 导出函数

- `git-current-branch`
- `git-branch-exists?`
- `route-test-command`
