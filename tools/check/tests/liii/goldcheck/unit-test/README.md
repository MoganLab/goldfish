# (liii goldcheck unit-test) 模块函数分类索引

单元测试规范检查总入口库，聚合重导出测试文件与测试目录合规检查相关接口。

## 查看函数文档

使用以下命令查看函数文档和测试用例：
```bash
bin/gf doc "函数名"
```

## 函数分类索引

### 一、单文件与目录规范检查
- `check-unit-test` - 检查单个单元测试文件内容格式规范（由 file 子模块实现）
- `check-unit-test-dirs` - 检查测试或源码文件所属测试目录规范（由 dirs 子模块实现）
- `unit-test-file?` - 判断文件是否为应遵循单元测试规范的文件（由 file 子模块实现）

### 二、文档标准段落定义
- `%standard-sections` - 单元测试文件文档注释标准小节标题列表（由 doc 子模块实现）

## 子模块文档

- [`(liii goldcheck unit-test dirs)`](dirs/README.md) - 测试目录规范检查
- [`(liii goldcheck unit-test doc)`](doc/README.md) - 文档解析与校验
- [`(liii goldcheck unit-test file)`](file/README.md) - 测试文件内容读取与规范检查
- [`(liii goldcheck unit-test source)`](source/README.md) - 源码与测试目录双向定位
