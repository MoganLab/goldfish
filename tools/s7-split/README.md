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

## 5. 当前拆分总表（\[1435\]）

截至当前，`src/s7.c` 行数已收敛至约 2,150 行（远低于 5,000 行目标），共有 115 个独立 `src/s7_*.c` 翻译单元在 `xmake.lua` 中注册。

### 5.1 翻译单元内联片段（`src/s7_inline_*.h`）

以下代码与 `eval` 内联循环高度耦合，跨翻译单元迁移会因 MSVC LTO 丢失内联导致 `tail-recursion` / `numeric-loop` 回退超过 5%。因此它们以**原位 `#include`** 方式保留在 `src/s7.c` 同一翻译单元内（片段文件首行与引用后均用 `#line` 对齐原逻辑行号，保持 `__LINE__` 与代码生成不变）：

| 内联头文件                             | 职责                                                                    |
| -------------------------------------- | ----------------------------------------------------------------------- |
| `src/s7_inline_core_types.h`           | 类型位与基础内存/GC 辅助、数值类型包装、类型错误辅助（含局部类型定义）  |
| `src/s7_inline_sym_let_helpers.h`      | small/big symbol set、局部槽位映射、let/slot 复制与优化清除辅助         |
| `src/s7_inline_equal_hooks.h`          | equal/equivalent 递归比较、hook 包装与 begin\_hook 调用辅助             |
| `src/s7_inline_let_exec.h`             | op\_let / op\_named\_let / op\_set\_s\_\* 等 let 与基础赋值执行器       |
| `src/s7_inline_set_closure_exec.h`     | set! 赋值优化器执行器（op\_set\_ops\*/op\_set\_normal）与闭包调用执行器 |
| `src/s7_inline_closure_star_helpers.h` | op\_closure\_star 尾部辅助、arity 检查与 apply 错误辅助                 |
| `src/s7_inline_rec_exec.h`             | op\_recur\_\* 尾递归组合执行器及闭包优化辅助                            |
| `src/s7_inline_eval_loop.h`            | eval 求值主循环（含内部标签与 switch 分派）                             |
| `src/s7_inline_field_bridges.h`        | s7i\_\* 跨 TU 字段/内部访问桥接函数（供兄弟模块调用）                   |

此外，局部宏定义块和完整的 `#if ... [#else ...] #endif` 条件块分别存放在 `src/s7_macro_part2_*.h`、`src/s7_if_part_*.h` 中，同样在原位置以 `#include` 引入；`s7.c` 中保留的 `s7i_*` 桥接函数均供其它拆分模块外部链接使用，不得删除或改为 `static`。

### 5.2 独立翻译单元模块总表（`src/s7_*.c`，共 115 个）

| 模块文件                    | 主要导出函数（节选）                                                                                                                |
| --------------------------- | ----------------------------------------------------------------------------------------------------------------------------------- |
| `src/s7_api_more.c`         | s7\_make\_keyword、s7\_round、s7\_setter、protect\_setter 等                                                                        |
| `src/s7_apply.c`            | vector\_is\_simple\_code、is\_simple\_code、g\_quasiquote\_1、g\_quasiquote 等                                                      |
| `src/s7_apply_core.c`       | apply\_list\_star、apply\_list\_error\_nr、g\_apply、s7\_apply\_function 等                                                         |
| `src/s7_arith.c`            | quotient\_i\_7ii、s7\_truncate、c\_quo\_dbl、quotient\_p\_pp 等                                                                     |
| `src/s7_arith_add.c`        | log\_chooser、add\_if\_overflow\_to\_real\_or\_big\_integer、add\_p\_pp、s7i\_add\_p\_pp 等                                         |
| `src/s7_arith_submul.c`     | negate\_p\_p、s7i\_negate\_p\_p、subtract\_if\_overflow\_to\_real\_or\_big\_integer、subtract\_p\_pp 等                             |
| `src/s7_c_object.c`         | s7\_is\_c\_object、s7\_c\_object\_type、s7\_c\_object\_let、g\_is\_c\_object 等                                                     |
| `src/s7_c_object_type.c`    | fallback\_free、fallback\_mark、fallback\_ref、fallback\_set 等                                                                     |
| `src/s7_c_pointer.c`        | s7\_is\_c\_pointer、s7\_is\_c\_pointer\_of\_type、s7\_c\_pointer\_type、c\_pointer\_info\_p\_p 等                                   |
| `src/s7_case.c`             | check\_case、op\_case\_i\_s、fx\_case\_a\_i\_s\_a、op\_case\_e\_g\_1 等                                                             |
| `src/s7_check_do.c`         | tree\_match、preserves\_type、simple\_stepper、is\_simple\_end 等                                                                   |
| `src/s7_check_lambda.c`     | key\_or\_constant\_arg、check\_lambda\_args、check\_lambda\_star\_args、check\_lambda 等                                            |
| `src/s7_check_let.c`        | check\_let、check\_let\_star、check\_letrec、check\_let\_temporarily                                                                |
| `src/s7_check_recur.c`      | check\_recur\_if\_and\_cond、check\_recur\_if、check\_recur                                                                         |
| `src/s7_check_set_cond.c`   | check\_cond、check\_set                                                                                                             |
| `src/s7_check_special.c`    | check\_quote、check\_and、check\_or、check\_if 等                                                                                   |
| `src/s7_check_tc.c`         | check\_tc\_when、check\_tc\_case、check\_tc\_cond\_n、check\_tc\_cond 等                                                            |
| `src/s7_choosers_init.c`    | make\_function\_with\_class、make\_unsafe\_function\_with\_class、set\_function\_chooser、init\_choosers                            |
| `src/s7_cl_meta.c`          | is\_h\_optimized、make\_closure\_unchecked、closure\_length                                                                         |
| `src/s7_closure.c`          | tree\_has\_escaper、is\_ok\_lambda、s7\_is\_dilambda、g\_dilambda 等                                                                |
| `src/s7_closure_make.c`     | add\_trace、add\_profile、tree\_has\_definer、cur\_op\_to\_caller 等                                                                |
| `src/s7_cond_expand.c`      | g\_reader\_cond、cond\_expand\_clause\_to\_tree、g\_cond\_expand                                                                    |
| `src/s7_cond_ops.c`         | op\_and\_pair\_p、op\_and\_ap、op\_and\_safe\_p1、op\_and\_safe\_p2 等                                                              |
| `src/s7_continuation.c`     | process\_continuation、mark\_continuation、is\_continuation\_b\_p、copy\_any\_list 等                                               |
| `src/s7_ctables.c`          | init\_ctables                                                                                                                       |
| `src/s7_debug.c`            | g\_profile\_out、g\_profile\_in、profile\_info\_out、clear\_profile\_info 等                                                        |
| `src/s7_define1.c`          | define\_funchecked、define1\_caller、op\_define1                                                                                    |
| `src/s7_dilambda.c`         | s7\_dilambda\_with\_environment、s7\_dilambda、s7\_typed\_dilambda、s7\_add\_to\_history 等                                         |
| `src/s7_do.c`               | opt\_do\_copy、opt\_dotimes、do\_let、do\_let\_or\_dotimes                                                                          |
| `src/s7_do_exec.c`          | op\_dox\_init、op\_dox、op\_dox\_step\_1、op\_dox\_step 等                                                                          |
| `src/s7_dtoa.c`             | fpconv\_dtoa                                                                                                                        |
| `src/s7_equiv_aux.c`        | integer\_equivalent、fraction\_equivalent、real\_equivalent、complex\_equivalent                                                    |
| `src/s7_error.c`            | fill\_error\_location、format\_to\_error\_port、error\_nr、s7\_error 等                                                             |
| `src/s7_eval.c`             | tree\_has\_definer\_or\_binder、is\_undefined\_feed\_to、is\_all\_fxable                                                            |
| `src/s7_eval_args.c`        | loaded\_library、check\_autoload\_and\_error\_hook、fixup\_macro\_d、check\_for\_cyclic\_code 等                                    |
| `src/s7_fb.c`               | fb\_lt\_ss、fb\_lt\_ts、fb\_num\_eq\_ss、fb\_num\_eq\_s0 等                                                                         |
| `src/s7_for_map.c`          | g\_for\_each\_closure、g\_for\_each\_closure\_2、g\_for\_each、op\_for\_each 等                                                     |
| `src/s7_fx.c`               | fx\_c、fx\_q、fx\_s、fx\_g 等                                                                                                       |
| `src/s7_fx_choose.c`        | x\_hash\_table\_ref\_ss、op\_safe\_closure\_s\_a、op\_safe\_closure\_a\_a、op\_safe\_closure\_ss\_a 等                              |
| `src/s7_fx_tc.c`            | fx\_tc\_case\_la、fx\_tc\_case\_l2a、fx\_tc\_case\_l3a、fx\_tc\_if\_a\_z\_la 等                                                     |
| `src/s7_fx_tree.c`          | fx\_tree\_outer、fx\_tree\_in、fx\_tree                                                                                             |
| `src/s7_gc.c`               | gc\_protect\_2、resize\_gc\_protect、s7\_gc\_protect、s7\_gc\_unprotect\_at 等                                                      |
| `src/s7_hash.c`             | free\_hash\_table、s7i\_set\_weak\_hash\_table、s7i\_set\_weak\_hash\_table\_iters、make\_hash\_table\_procedures 等                |
| `src/s7_implicit_set.c`     | pair3\_cfunc、set\_pair3、pair4\_cfunc、set\_pair4 等                                                                               |
| `src/s7_init.c`             | s7i\_is\_bignum\_object、s7\_set\_bignum\_enabled、s7\_is\_bignum\_enabled、g\_set\_bignum\_hooks 等                                |
| `src/s7_init_opt.c`         | init\_fx\_function、init\_opt\_functions、init\_features                                                                            |
| `src/s7_init_wrappers.c`    | init\_wrappers、syntax、definer\_syntax、binder\_syntax 等                                                                          |
| `src/s7_iterator.c`         | s7\_is\_iterator、s7\_iterator\_is\_at\_end、g\_is\_iterator、g\_iterator\_sequence 等                                              |
| `src/s7_iterator_core.c`    | is\_iterator\_b\_7p、iterator\_copy、iterator\_quit、hash\_table\_iterate 等                                                        |
| `src/s7_lambda_star.c`      | transfer\_macro\_info、op\_lambda\_star、op\_lambda\_star\_unchecked、star\_set 等                                                  |
| `src/s7_let_core.c`         | make\_semipermanent\_let、checked\_slot\_set\_value、let\_fill、let\_length 等                                                      |
| `src/s7_let_temp.c`         | op\_let\_temp\_unchecked、op\_let\_temp\_init1\_1、op\_let\_temp\_init1、op\_let\_temp\_s7 等                                       |
| `src/s7_letrec_gr.c`        | op\_let\_star\_shadowed、op\_let\_star\_na、op\_let\_star\_na\_a、op\_named\_let\_star 等                                           |
| `src/s7_liii_bitwise.c`     | g\_logior、logior\_i\_ii、logior\_i\_iii、g\_logior\_ii 等                                                                          |
| `src/s7_liii_hash_table.c`  | s7\_is\_hash\_table、g\_is\_hash\_table、g\_hash\_table\_size、hash\_table\_size\_i\_7p 等                                          |
| `src/s7_liii_list.c`        | g\_is\_null、g\_is\_pair、g\_is\_list、g\_is\_proper\_list 等                                                                       |
| `src/s7_liii_record.c`      | g\_define\_record\_type、glue\_liii\_record                                                                                         |
| `src/s7_liii_string.c`      | g\_is\_string、g\_char\_position、char\_position\_p\_ppi、g\_char\_position\_csi 等                                                 |
| `src/s7_liii_tree.c`        | tree\_is\_cyclic、g\_tree\_is\_cyclic、tree\_len、tree\_leaves\_i\_7p 等                                                            |
| `src/s7_liii_vector.c`      | g\_make\_vector、g\_vector\_fill、g\_is\_vector、g\_is\_float\_vector 等                                                            |
| `src/s7_list_core.c`        | s7\_cons、cons\_unchecked、semipermanent\_cons、semipermanent\_list 等                                                              |
| `src/s7_load.c`             | load\_shared\_object、load\_file\_1、s7\_load\_with\_environment、s7\_load 等                                                       |
| `src/s7_macro_exec_v2.c`    | check\_define、check\_macro、op\_macro、op\_macro\_d 等                                                                             |
| `src/s7_module.c`           | g\_load\_path\_set、g\_features\_set、g\_libraries\_set                                                                             |
| `src/s7_number.c`           | make\_simple\_ratio、make\_simpler\_ratio、make\_simpler\_ratio\_or\_integer、make\_nan\_with\_payload 等                           |
| `src/s7_number_reader.c`    | g\_sharp\_readers\_set、inchar、backchar、resize\_strbuf 等                                                                         |
| `src/s7_object_equal.c`     | s7\_is\_eq、is\_eq\_p\_pp、s7\_is\_eqv、is\_eqv\_p\_pp 等                                                                           |
| `src/s7_object_let.c`       | byte\_vector\_to\_list、hash\_table\_to\_list、iterator\_to\_list、c\_obj\_to\_list 等                                              |
| `src/s7_object_seq_ops.c`   | reverse\_p\_p、g\_reverse\_in\_place、s7\_fill、s7i\_vector\_append 等                                                              |
| `src/s7_object_sequence.c`  | pair\_length、nil\_length、v\_length、str\_length 等                                                                                |
| `src/s7_op_cond.c`          | op\_cond\_unchecked、op\_cond\_simple、op\_cond\_simple\_o、op\_cond1 等                                                            |
| `src/s7_op_define.c`        | op\_define\_unchecked、op\_define\_constant、op\_define\_constant1、check\_define\_macro 等                                         |
| `src/s7_op_let_rem.c`       | op\_named\_let\_1、op\_let\_1、op\_let、op\_let\_star1 等                                                                           |
| `src/s7_op_names.c`         | 核心实现函数                                                                                                                        |
| `src/s7_op_tc.c`            | wrap\_let\_with\_slot、tick\_tc、op\_tc\_case\_la、op\_tc\_when\_la 等                                                              |
| `src/s7_op_unknown.c`       | op\_c\_a、op\_c\_s、fixup\_unknown\_op、unknown\_unknown 等                                                                         |
| `src/s7_optimize_core.c`    | find\_uncomplicated\_symbol、optimize\_expression、optimize、body\_is\_safe 等                                                      |
| `src/s7_optimize_func.c`    | safe\_c\_aa\_to\_ag\_ga、fxify\_closure\_s、fxify\_closure\_a、optimize\_closure\_sym 等                                            |
| `src/s7_optimizer.c`        | alloc\_opt\_info、opt\_types\_match、d\_to\_p、d\_to\_p\_nr 等                                                                      |
| `src/s7_optimizer_bool.c`   | opt\_bool\_any、opt\_bool\_any\_nv、p\_to\_b、opt\_b\_s 等                                                                          |
| `src/s7_optimizer_cell.c`   | opt\_cell\_any\_nv、opt\_p\_ii\_ss\_add、opt\_p\_substring\_uncopied\_ssf、opt\_p\_c 等                                             |
| `src/s7_optimizer_float.c`  | opt\_float\_symbol、opt\_float\_any\_nv、opt\_d\_c、opt\_d\_s 等                                                                    |
| `src/s7_optimizer_int.c`    | opt\_integer\_symbol、opt\_int\_any\_nv、i\_to\_p、i\_to\_p\_nr 等                                                                  |
| `src/s7_optimizer_syntax.c` | opt\_real\_symbol、opt\_simple\_symbol、opt\_make\_float、opt\_make\_int 等                                                         |
| `src/s7_port.c`             | s7\_is\_input\_port、s7\_is\_output\_port、g\_is\_input\_port、g\_is\_output\_port 等                                               |
| `src/s7_public_api.c`       | s7\_eval、s7\_eval\_with\_location、g\_eval、s7\_call 等                                                                            |
| `src/s7_r7rs_library.c`     | glue\_r7rs\_library                                                                                                                 |
| `src/s7_reader.c`           | back\_up\_stack、read\_block\_comment、read\_excl\_comment、read\_sharp 等                                                          |
| `src/s7_rec_tc.c`           | oprec\_i\_if\_a\_a\_opla\_laq、oprec\_i\_if\_a\_a\_opla\_laq\_0、oprec\_d\_if\_a\_a\_opla\_laq、oprec\_if\_a\_a\_opla\_laq 等       |
| `src/s7_safe.c`             | do\_symbol\_is\_safe、let\_symbol\_is\_safe、let\_symbol\_is\_safe\_or\_listed、let\_star\_symbol\_is\_safe 等                      |
| `src/s7_safe_closure.c`     | op\_safe\_closure\_star\_a1、op\_safe\_closure\_star\_a、op\_safe\_closure\_star\_ka、op\_safe\_closure\_star\_aa 等                |
| `src/s7_scheme_base.c`      | is\_NaN、safe\_strlen、safe\_strcmp、local\_strncmp 等                                                                              |
| `src/s7_scheme_char.c`      | init\_scheme\_char\_tables、g\_char\_to\_integer、char\_to\_integer\_i\_7p、char\_to\_integer\_p\_p 等                              |
| `src/s7_scheme_complex.c`   | magnitude\_p\_p、g\_magnitude、magnitude\_i\_i、magnitude\_d\_d 等                                                                  |
| `src/s7_scheme_cxr.c`       | caar\_p\_p、cadr\_p\_p、cdar\_p\_p、cddr\_p\_p 等                                                                                   |
| `src/s7_scheme_file.c`      | is\_directory、open\_input\_file\_1、s7\_open\_input\_file、g\_open\_input\_file 等                                                 |
| `src/s7_scheme_format.c`    | format\_to\_port\_1、s7i\_is\_columnizing、g\_format、g\_format\_f 等                                                               |
| `src/s7_scheme_inexact.c`   | sqrt\_p\_p、g\_sqrt、s7\_is\_nan、g\_is\_nan 等                                                                                     |
| `src/s7_scheme_let.c`       | g\_unlet、s7\_is\_let、g\_is\_let、s7\_is\_openlet 等                                                                               |
| `src/s7_scheme_predicate.c` | g\_not、g\_is\_procedure、g\_is\_complex、g\_is\_byte 等                                                                            |
| `src/s7_scheme_read.c`      | file\_read\_char、function\_read\_char、string\_read\_char、output\_read\_char 等                                                   |
| `src/s7_scheme_symbol.c`    | s7\_is\_symbol、s7\_is\_keyword、s7\_is\_syntax、s7\_keyword\_to\_symbol 等                                                         |
| `src/s7_scheme_write.c`     | shared\_ref、flip\_ref、peek\_shared\_ref\_1、peek\_shared\_ref 等                                                                  |
| `src/s7_setters.c`          | b\_simple\_setter、b\_is\_boolean\_setter、b\_is\_byte\_vector\_setter、b\_is\_c\_object\_setter 等                                 |
| `src/s7_slot_lookup.c`      | is\_proper\_quote、inline\_lookup\_from、s7i\_lookup\_p\_p、lookup\_slot\_from 等                                                   |
| `src/s7_sort.c`             | g\_sort、vector\_into\_list、vector\_into\_fi\_vector、vector\_into\_string 等                                                      |
| `src/s7_stacktrace.c`       | s7i\_find\_error\_location、s7\_stacktrace、g\_stacktrace、sl\_set\_stacktrace\_defaults 等                                         |
| `src/s7_starlet.c`          | is\_starlet\_field\_immutable、starlet\_length、make\_starlet、starlet 等                                                           |
| `src/s7_string.c`           | s7\_is\_string、s7\_string\_length、wrap\_string、s7\_make\_string\_wrapper 等                                                      |
| `src/s7_symbol.c`           | make\_semipermanent\_slot、new\_symbol、symbol\_table\_find\_by\_name、s7\_symbol\_table\_find\_name 等                             |
| `src/s7_syntax_rules.c`     | glue\_syntax\_rules                                                                                                                 |
| `src/s7_tc.c`               | opinit\_if\_a\_a\_opla\_laq、opinit\_if\_a\_a\_opl2a\_l2aq、opinit\_if\_a\_a\_opl3a\_l3aq、opinit\_if\_a\_a\_if\_a\_a\_opla\_laq 等 |
| `src/s7_tvec_ops.c`         | s7i\_univect\_ref\_float、float\_vector\_ref\_p\_pp、s7i\_float\_vector\_ref\_p\_pp、float\_vector\_set\_p\_pip 等                  |
| `src/s7_vec_api.c`          | s7\_is\_vector、s7\_vector\_length、s7\_int\_vector\_ref、s7\_int\_vector\_set 等                                                   |
| `src/s7_vec_api2.c`         | s7\_is\_float\_vector、s7\_is\_complex\_vector、s7\_is\_int\_vector、s7\_is\_byte\_vector 等                                        |
| `src/s7_vector_core.c`      | t\_vector\_setter、typed\_vector\_typer\_symbol、port\_write\_vector\_typer、typed\_vector\_type\_error\_nr 等                      |
