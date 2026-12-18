;; datum comment (#;)
;; R7RS 2.2 / 7.1.1: `#;<datum>` 是 datum 注释，reader 读取并丢弃紧随其后的
;; 一个 datum，它不出现在外层数据结构中。被丢弃的 datum 仍必须是语法合法的
;; datum；其后无 datum 时为 read-error。多个 `#;` 可级联（每个吃掉一个
;; datum），亦可作用于点号后的尾项或嵌套子表。
;;
;; 语法
;; ----
;; #;<datum>
;;
;; 参数
;; ----
;; <datum> : any
;; 紧随 `#;` 的一个合法 Scheme datum，被读取并丢弃。
;;
;; 返回值
;; ----
;; unspecified
;; `#;` 本身不产生值；reader 跳过 <datum> 后继续读取后续 token。
;;
;; 说明
;; ----
;; 1. `#;` 读取并丢弃下一个 datum（"skip"），等价于"跳过"它。
;; 2. 被跳过的 datum 可以是原子或复合（列表/向量/字符串等）。
;; 3. 多个 `#;` 级联：每个 `#;` 各跳过一个 datum，因此 `#; #;b` 等价于
;;    先跳过 `#;b`（其本身跳过 `b`），净效果是跳过 `b` 及其后一个 datum。
;; 4. 点号后的 `#;` 跳过其后 datum，剩余项作为尾项。
;; 5. 跳过后若留下非法的点对结构（如 `(#;a . b)` 把唯一的 car 跳过、留下
;;    裸 `. b`），Chez/R7RS 视为 read-error。
;;
;; Chez Scheme 10.4 行为对齐（见各 case 的 expected）。

(import (liii check) (scheme read) (scheme base))
(check-set-mode! 'report-failed)

;; --- 基础：跳过原子 datum ---
(check (read (open-input-string "#;a b")) => 'b)
(check (read (open-input-string "(#;a b)")) => '(b))
(check (read (open-input-string "(x #;a b)")) => '(x b))
(check (read (open-input-string "(#;a b c)")) => '(b c))

;; --- 跳过复合 datum ---
(check (read (open-input-string "(#;(* 2 3) b)")) => '(b))
(check (read (open-input-string "(+ 1 #;(* 2 3) 4)")) => '(+ 1 4))
(check (read (open-input-string "(+ #;(* 2 3) 1 4)")) => '(+ 1 4))
(check (read (open-input-string "(+ 1 #;a 4)")) => '(+ 1 4))

;; --- 级联 #; ---
;; 每个 #; 吃掉下一个 datum；#; #;b 先吃 #;b（其吃 b），故净吃 b 与其后的 c。
(check (read (open-input-string "(#;a #;b c)")) => '(c))
(check (read (open-input-string "(a #; #;b c d)")) => '(a d))
(check (read (open-input-string "(a #; (b #;c d) e)")) => '(a e))

;; --- 跳过不同类型 datum ---
(check (read (open-input-string "(#;\"str\" x)")) => '(x))
(check (read (open-input-string "(#;#(1 2) x)")) => '(x))
(check (read (open-input-string "(#;#t x)")) => '(x))
(check (read (open-input-string "(#;123 x)")) => '(x))

;; --- 点号后 #; 跳过尾项 ---
;; (a . #;b c)：#; 跳过 b，剩余 c 作为尾项 -> (a . c)
(check (read (open-input-string "(a . #;b c)")) => '(a . c))

;; --- 顶层 #; ---
(check (read (open-input-string "#;a b")) => 'b)
(check (read (open-input-string "#;#;a b c")) => 'c)

;; --- 错误情形：跳过后留下非法点对结构（对齐 Chez read-error）---
;; (#;a . b)：#;a 跳过唯一的 car a，留下 ". b" 裸点号 -> read-error
(check-catch 'read-error (read (open-input-string "(#;a . b)")))
;; (a . #;b)：点号后 #;b 跳过 b，点号后无 datum -> read-error
(check-catch 'read-error (read (open-input-string "(a . #;b)")))
;; (a #;. b)：#; 试图吃 "."，而裸点号不是合法 datum -> read-error
(check-catch 'read-error (read (open-input-string "(a #;. b)")))
;; (#;x #;y . z)：所有 car 被 #; 跳过，留下 ". z" 裸点号 -> read-error
(check-catch 'read-error (read (open-input-string "(#;x #;y . z)")))

;; --- 末尾无 datum 可吃 ---
;; R7RS 7.1.1 / Chez：#; 后无完整 datum（端口耗尽）时为 read-error。
;; 之前 Goldfish 的 #; reader 丢弃 (read) 结果不检查 EOF，静默返回 #<eof>，
;; 现已修正为 read-error。
(check-catch 'read-error (read (open-input-string "#;")))
;; 嵌套 #; 之后 EOF 同样为 read-error：#;#;a 后无 datum 可吃
(check-catch 'read-error (read (open-input-string "#;#;a")))

(check-report)
