# (liii tui keys table) 模块函数索引

`(liii tui keys table)` 提供终端按键码表的底层查询函数，将
控制字节、转义序列的终结字节与数字参数转换为按键名或修饰键
前缀，供 `(liii tui keys parser)` 解析按键流时使用。

使用时导入：

```scheme
(import (liii tui keys table))
```

## 查看函数文档

使用以下命令查看函数文档和测试用例：

```bash
gf doc %ctrl-char-key
```

## 函数分类索引

### 控制字节
- `%ctrl-char-key` - 将 ASCII 控制字节转换为控制键名

### 转义序列
- `%ss3-key` - 将 SS3 (ESC O X) 序列的终结字节转换为按键名
- `%csi-final-key` - 将 CSI 序列的终结字节转换为按键名
- `%tilde-key` - 将 CSI ~ 序列的数字参数转换为按键名
- `%linux-fn-key` - 将 Linux 控制台功能键字节转换为功能键名

### 修饰键
- `%modifier-prefix` - 将修饰键代码转换为键名前缀字符串
- `%alt-wrap` - 把 Meta 前缀与基础键名合成为 alt- 组合键名

### 双 ESC Meta 序列判定
- `%csi-final-byte?` - 判断字节是否为 CSI 序列终结字节（0x40~0x7E）
- `%csi-meta-prefix?` - 判断字节是否为双 ESC Meta 序列中允许的序列起始字节（[ 或 O）
- `%meta-escape-prefix?` - 判断字节流是否为双 ESC Meta 序列前缀（macOS Option=Esc+）
- `%meta-escape-complete?` - 判断双 ESC Meta 序列字节是否已聚齐

## 设计说明

- CSI 终结字节范围 0x40~0x7E：序列到此结束（`%csi-final-byte?`）。
- `%alt-wrap` 合成 alt- 组合键时，键名是否已带 alt- 前缀（裸 `"alt-"` 不算）；
  `'escape`、`#f` 与非符号键原样返回；键名已带 alt- 前缀则原样保留（重复 Meta
  合并，如 `ESC ESC [1;3A → alt-up`）；其余拼 alt- 前缀（如
  `ESC ESC [1;5A → alt-ctrl-up`）。
- 双 ESC Meta 序列中第二个 ESC 之后允许的序列起始字节：`[`（91）开 CSI、`O`
  （79）开 SS3（`%csi-meta-prefix?`）。
- `%meta-escape-prefix?` 判断 bytes（按到达顺序）是否为双 ESC Meta 序列前缀：
  macOS 终端把 Option 键配置为 Meta/Esc+ 时，Option+方向键等发送
  `ESC ESC [ A` 之类序列，第二个 ESC 是 Meta 前缀而非独立按键；含仅
  `ESC ESC` 两字节的待定形态（第三字节未到达时无法排除）。
- `%meta-escape-complete?` 判断双 ESC Meta 序列是否已聚齐：与 CSI 序列同用
  终结字节判定，`ESC ESC [ ... <终结字节>` 与 `ESC ESC O <键>` 均至少 4 字节。
