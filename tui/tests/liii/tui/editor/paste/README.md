# (liii tui editor paste) 模块函数索引

`(liii tui editor paste)` 提供 bracketed paste 识别、换行/制表符规范化、大段粘贴折叠为占位标记（[paste #N ...]）以及提交时的递归展开恢复功能。

使用时导入：

```scheme
(import (liii tui editor paste))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc make-paste-registry
```

## 函数分类索引

### 粘贴转义识别与归一化
- `%bracketed-paste?` - 判定是否为 bracketed paste 转义序列
- `%bracketed-paste-content` - 提取纯文本内容
- `%paste-normalize` - 归一化换行、Tab 与控制字符
- `%paste-large?` - 判定是否为大段粘贴

### 粘贴注册表管理
- `make-paste-registry` - 创建粘贴注册表实例
- `paste-registry-add!` - 登记大段文本并生成标记
- `paste-registry-count` - 获取当前登记数
- `paste-registry-remove!` - 删除标记项
- `paste-registry-clear!` - 清空注册表
- `paste-registry-snapshot` - 捕获状态快照
- `paste-registry-restore!` - 从快照恢复

### 占位标记与展开
- `paste-expand` - 展开文本中的所有占位标记
- `paste-marker-at-start` - 检测位置是否为标记开头
- `paste-marker-at-end` - 检测位置是否为标记结尾

## 设计说明

### 粘贴内容折叠

超过阈值的粘贴在编辑器中只保留 `[paste #N ...]` 标记，原文保存在注册表
里，提交时再由 `paste-expand` 展开。阈值：>10 行 或 >1000 字符；字符数
优先于行数展示。归一化把 CRLF/CR 转为 LF、Tab 转为 4 空格，并过滤除换行
外的控制字符。

### 注册表与撤销

注册表 entry 为 `(marker . content)`；快照/恢复时 entries 与 counter 均为
不可变数据，撤销栈直接持引用。

### 标记匹配与展开

- `%marker-at?` 检查 text 的字节位置 i 起是否恰好是 marker（标记均为 ASCII，
  UTF-8 多字节序列中不会出现 ASCII 字节，按字节比较安全）。
- `paste-expand` 把文本中的标记展开为真实内容：单趟从左到右扫描，只有
  文本里原有的标记会被展开，替换进来的内容不再参与后续匹配，粘贴原文
  中恰好含有的旧标记文本保持字面，不会被二次展开。标记都以 `[` 开头，
  其余字节直接跳过。
- A marker contains no nested brackets: 一次按字节搜索前缀，再检查最近的
  左括号是否命中活动注册表。
- `paste-marker-at-end` 返回光标前是否恰好以一个有效标记结尾
  `(marker . start-col)` 或 `#f`；`paste-marker-at-start` 返回光标处是否以
  一个有效标记开头 `(marker . end-col)` 或 `#f`。
