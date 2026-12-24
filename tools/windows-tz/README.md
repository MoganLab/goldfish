# tools/windows-tz

从 CLDR supplemental 数据文件 `windowsZones.xml` 生成 `src/liii_date_time_windows_tz.h`。

数据来源：<https://github.com/unicode-org/cldr>。

## 用法

从仓库根目录执行：

```bash
bin/gf tools/windows-tz/gen.scm <path-to>/windowsZones.xml
```

输出路径默认为 `src/liii_date_time_windows_tz.h`；可传入第二个参数覆盖：

```bash
bin/gf tools/windows-tz/gen.scm <xml> <output-header>
```

## 模块函数

- `attr-value` - 从 mapZone 行中提取 `attr="..."` 属性值，找不到返回 `#f`
- `parse-zones` - 从 territory="001" 条目收集 `(windows-name . iana-name)` 对
