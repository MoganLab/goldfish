;; codepoint->utf8
;; 将 Unicode 码点转换为 UTF-8 编码的字节向量。
;;
;; 语法
;; ----
;; (codepoint->utf8 codepoint)
;;
;; 参数
;; ----
;; codepoint : integer
;; Unicode 码点（0 到 #x10FFFF）。
;;
;; 返回值
;; ----
;; bytevector
;; UTF-8 编码的字节向量。
;;
;; 描述
;; ----
;; 编码规则：
;; - U+0000 到 U+007F: 1 字节编码
;; - U+0080 到 U+07FF: 2 字节编码
;; - U+0800 到 U+FFFF: 3 字节编码
;; - U+10000 到 U+10FFFF: 4 字节编码
;;
;; 错误处理
;; ----
;; value-error 当码点超出 Unicode 范围时。
;; type-error 当参数不是整数时。

(import (liii check) (liii unicode) (liii base))

(check-set-mode! 'report-failed)

;; 1 字节编码 (U+0000 到 U+007F)
(check (codepoint->utf8 72) => #u8(72))
(check (codepoint->utf8 0) => #u8(0))
(check (codepoint->utf8 127) => #u8(127))
(check (codepoint->utf8 65) => #u8(65))

;; 2 字节编码 (U+0080 到 U+07FF)
(check (codepoint->utf8 164) => #u8(194 164))
(check (codepoint->utf8 128) => #u8(194 128))
(check (codepoint->utf8 2047) => #u8(223 191))

;; 3 字节编码 (U+0800 到 U+FFFF)
(check (codepoint->utf8 20013) => #u8(228 184 173))
(check (codepoint->utf8 2048) => #u8(224 160 128))
(check (codepoint->utf8 65535) => #u8(239 191 191))

;; 4 字节编码 (U+10000 到 U+10FFFF)
(check (codepoint->utf8 128077) => #u8(240 159 145 141))
(check (codepoint->utf8 65536) => #u8(240 144 128 128))
(check (codepoint->utf8 1114111) => #u8(244 143 191 191))

;; 常见字符测试
(check (codepoint->utf8 128640) => #u8(240 159 154 128))
(check (codepoint->utf8 127881) => #u8(240 159 142 137))

;; 与 utf8->codepoint 互逆操作
(check (utf8->codepoint (codepoint->utf8 72)) => 72)
(check (utf8->codepoint (codepoint->utf8 20013)) => 20013)
(check (utf8->codepoint (codepoint->utf8 128077)) => 128077)
(check (utf8->codepoint (codepoint->utf8 1114111)) => 1114111)

;; 错误处理
(check-catch 'value-error (codepoint->utf8 -1))
(check-catch 'value-error (codepoint->utf8 1114112))
(check-catch 'type-error (codepoint->utf8 "not-an-integer"))
(check-catch 'type-error (codepoint->utf8 #\A))

;; 错误处理：代理区码点 U+D800..U+DFFF 不是合法的 Unicode 标量值
(check-catch 'value-error (codepoint->utf8 55296))
(check-catch 'value-error (codepoint->utf8 57343))
;; 代理区边界：U+D7FF 与 U+E000 合法
(check (codepoint->utf8 55295) => #u8(237 159 191))
(check (codepoint->utf8 57344) => #u8(238 128 128))

(check-report)
