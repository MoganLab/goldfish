# (liii match) 模式匹配模块函数分类索引

`(liii match)` 提供卫生宏模式匹配（Pattern Matching）功能，
基于 Alex Shinn 的经典卫生模式匹配实现。

## 上游来源

`match-core.scm` 原始版本由 Alex Shinn 编写，置于公有领域（Public Domain），所有 warranties 均被 disclaimed。原始版本写于 2006/11/29，详见 [SRFI 204](https://srfi.schemers.org/srfi-204/)。

该实现是 Andrew Wright 的流行 [match](http://www.cs.indiana.edu/scheme-repository/code.match.html) 包的完整超集，使用完全可移植的 `syntax-rules` 编写，因此保持卫生。最显著的扩展包括：非线性模式（同一标识符出现多次）、省略号后的尾模式，以及实验性的树模式。

### 变更日志

- 2021/06/21 - fix for `(a ...)' patterns where `a' is already bound
- 2020/09/04 - perf fix for `not`; rename `..=`, `..=`, `..1' per SRFI 204
- 2020/08/21 - fixing match-letrec with unhygienic insertion
- 2020/07/06 - adding `..=' and `..=' patterns; fixing ,@ patterns
- 2016/10/05 - treat keywords as literals, not identifiers, in Chicken
- 2016/03/06 - fixing named match-let
- 2015/05/09 - fixing bug in var extraction of quasiquote patterns
- 2014/11/24 - adding Gauche's `@' pattern for named record field matching
- 2012/12/26 - wrapping match-let&co body in lexical closure
- 2012/11/28 - fixing typo s/vetor/vector
- 2012/05/23 - fixing combinatorial explosion of code in certain or patterns
- 2011/09/25 - fixing bug when directly matching an identifier repeated
- 2011/01/27 - fixing bug when matching tail patterns against improper lists
- 2010/09/26 - adding `..1' patterns
- 2010/09/07 - fixing identifier extraction in some `...' and `***' patterns
- 2009/11/25 - adding `***' tree search patterns
- 2008/03/20 - fixing bug where (a ...) matched non-lists
- 2008/03/15 - removing redundant check in vector patterns
- 2008/03/06 - you can use `...' portably now
- 2007/09/04 - fixing quasiquote patterns
- 2007/07/21 - allowing ellipsis patterns in non-final list positions
- 2007/04/10 - fixing potential hygiene issue in match-check-ellipsis
- 2007/04/08 - clean up, commenting
- 2006/12/24 - bugfixes
- 2006/12/01 - non-linear patterns, shared variables in OR, get!/set!

## 使用说明

```scheme
(import (liii match))
```

## 查看函数文档

```bash
gf doc liii/match
gf doc match
gf doc match-lambda
```

## 函数与宏分类索引

### 一、核心匹配宏

- `match` - 表达式模式匹配，按序测试各分支模式并求值首个命中分支

### 二、过程式匹配宏

- `match-lambda` - 创建单参数过程，对其参数进行模式匹配
- `match-lambda*` - 创建变参过程，对其参数列表整体进行模式匹配

### 三、绑定式匹配宏

- `match-let` - 并行解构绑定（支持具名循环 named let）
- `match-let*` - 顺序依赖解构绑定
- `match-letrec` - 递归解构绑定（支持相互递归）
