# (liii gfproject version) 模块函数分类索引

`(liii gfproject version)` 负责读取与运行期检查 `gfproject.json` 顶层 `goldfish_version` 字段，
声明项目支持的 Goldfish 版本范围。版本范围语义由 `(liii semver)` 提供。

## 查看函数文档

```bash
gf doc liii/gfproject/version
```

## 函数分类索引

- `gfproject-goldfish-version` - 读取 `goldfish_version` 字段字符串或 #f
- `gfproject-check-goldfish-version!` - 检查指定配置的版本声明
- `gfproject-check-local-project!` - 检查当前项目本地 gfproject.json
- `gfproject-check-tool-project!` - 检查 tool-root 所属外部项目 gfproject.json

## 版本范围语法

`goldfish_version` 为可选字符串字段，缺省时不限制版本。支持以下写法：

| 写法 | 含义 |
| --- | --- |
| `"18.11.83"` | 精确匹配 |
| `"=18.11.83"` | 精确匹配 |
| `">=18.11.0"` | 最低支持版本 |
| `"<19.0.0"` | 低于指定版本 |
| `">=18.11.0, <19.0.0"` | 左闭右开区间 |

多个条件以英文逗号 `,` 分隔，条件之间为 AND（同时满足）关系；运算符与版本之间允许空白。
