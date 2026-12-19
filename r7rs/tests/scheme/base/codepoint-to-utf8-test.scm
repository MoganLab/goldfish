;; codepoint->utf8 (boot primitive)
;; 将 Unicode 码点转换为 UTF-8 编码的字节向量。
;;
;; 本原语定义在 r7rs/scheme/boot.scm 的 rootlet 中，供 (scheme char) 等
;; R7RS 库使用，避免 R7RS 库反向依赖 (liii unicode)。
;;
;; 语法
;; ----
;; (codepoint->utf8 codepoint)
;;
;; 参数
;; ----
;; codepoint : integer
;;
;; 返回值
;; ----
;; bytevector
;;
;; 错误处理
;; ----
;; value-error 当码点超出 Unicode 范围或落入代理区 (U+D800..U+DFFF) 时。
;; type-error 当参数不是整数时。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 1 字节编码 (U+0000 到 U+007F)
(check (codepoint->utf8 72) => #u8(72))
(check (codepoint->utf8 0) => #u8(0))
(check (codepoint->utf8 127) => #u8(127))

;; 2 字节编码 (U+0080 到 U+07FF)
(check (codepoint->utf8 128) => #u8(194 128))
(check (codepoint->utf8 2047) => #u8(223 191))

;; 3 字节编码 (U+0800 到 U+FFFF，不含代理区)
(check (codepoint->utf8 2048) => #u8(224 160 128))
(check (codepoint->utf8 65535) => #u8(239 191 191))

;; 4 字节编码 (U+10000 到 U+10FFFF)
(check (codepoint->utf8 65536) => #u8(240 144 128 128))
(check (codepoint->utf8 1114111) => #u8(244 143 191 191))

;; 代理区边界：U+D7FF (55295) 合法，U+E000 (57344) 合法
(check (codepoint->utf8 55295) => #u8(237 159 191))
(check (codepoint->utf8 57344) => #u8(238 128 128))

;; 错误处理：代理区码点 U+D800..U+DFFF 不是合法的 Unicode 标量值
(check-catch 'value-error (codepoint->utf8 55296))
(check-catch 'value-error (codepoint->utf8 57343))
(check-catch 'value-error (codepoint->utf8 56320))

;; 错误处理：超出 Unicode 范围
(check-catch 'value-error (codepoint->utf8 -1))
(check-catch 'value-error (codepoint->utf8 1114112))

;; 错误处理：类型错误
(check-catch 'type-error (codepoint->utf8 "not-an-integer"))

(check-report)
