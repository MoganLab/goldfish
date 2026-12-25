;; input-port?, output-port?, port-closed?, binary-port?, textual-port?
;; S7 内置的端口类型判断与状态查询原语。
;;
;; 语法
;; ----
;; (input-port? obj)
;; (output-port? obj)
;; (port-closed? obj)
;; (binary-port? obj)
;; (textual-port? obj)
;;
;; 参数
;; ----
;; obj : any?
;; 被检查的对象。
;;
;; 返回值
;; ----
;; input-port?   => boolean?
;; output-port?  => boolean?
;; port-closed?  => boolean?
;; binary-port?  => boolean?
;; textual-port? => boolean?
;;
;; 说明
;; ----
;; 本测试在拆分 s7.c 的 Port 类型判断与状态查询前建立回归基线，
;; 覆盖输入/输出/文本/二进制端口、字符串端口、文件端口、
;; 关闭状态以及非端口参数的处理。非端口对象对 port-closed? 抛 type-error，
;; 对 binary-port?/textual-port? 返回 #f。

(import (liii check))

(check-set-mode! 'report-failed)

;; ---- 非端口对象 ----

(check (input-port? 123) => #f)
(check (input-port? "abc") => #f)
(check (input-port? 'foo) => #f)
(check (input-port? (cons 1 2)) => #f)
(check (input-port? (inlet)) => #f)
(check (input-port? #f) => #f)
(check (input-port? #t) => #f)

(check (output-port? 123) => #f)
(check (output-port? "abc") => #f)
(check (output-port? 'foo) => #f)
(check (output-port? #f) => #f)

(check (binary-port? '()) => #f)
(check (binary-port? "abc") => #f)
(check (binary-port? 123) => #f)
(check (binary-port? #f) => #f)

(check (textual-port? '()) => #f)
(check (textual-port? "abc") => #f)
(check (textual-port? 123) => #f)
(check (textual-port? #f) => #f)

(check-catch 'type-error (port-closed? 123))
(check-catch 'type-error (port-closed? "abc"))
(check-catch 'type-error (port-closed? 'foo))
(check-catch 'type-error (port-closed? (inlet)))

;; ---- 文本输入字符串端口 ----

(let ((p (open-input-string "abc")))
  (check (input-port? p) => #t)
  (check (output-port? p) => #f)
  (check (port-closed? p) => #f)
  (check (binary-port? p) => #f)
  (check (textual-port? p) => #t)
  (close-input-port p)
  (check (port-closed? p) => #t)
  (check (input-port? p) => #t)
  (check (output-port? p) => #f)
  (check (textual-port? p) => #t)
  (check (binary-port? p) => #f)
)

;; ---- 文本输出字符串端口 ----

(let ((p (open-output-string)))
  (check (input-port? p) => #f)
  (check (output-port? p) => #t)
  (check (port-closed? p) => #f)
  (check (binary-port? p) => #f)
  (check (textual-port? p) => #t)
  (close-output-port p)
  (check (port-closed? p) => #t)
)

;; ---- 当前标准输入输出端口 ----

(check (input-port? (current-input-port)) => #t)
(check (output-port? (current-input-port)) => #f)
(check (input-port? (current-output-port)) => #f)
(check (output-port? (current-output-port)) => #t)
(check (binary-port? (current-input-port)) => #f)
(check (binary-port? (current-output-port)) => #f)

;; ---- 端口行号访问：port-line-number ----

(let ((p (open-input-string "x\ny")))
  (check (integer? (port-line-number p)) => #t)
  (check (port-line-number p) => 0)
  ;; 默认参数省略时使用当前输入端口
  (check (integer? (port-line-number)) => #t)
  (set! (port-line-number p) 17)
  (check (port-line-number p) => 17)
  (close-input-port p)
  ;; 关闭后的端口仍可读取行号
  (check (port-line-number p) => 17)
)

;; ---- 端口文件名访问：port-filename ----

(let ((p (open-input-string "abc")))
  (check (port-filename p) => "")
  ;; 无参数时使用当前输入端口（本测试文件），返回字符串
  (check (string? (port-filename)) => #t)
  (close-input-port p)
  ;; 关闭后的端口调用 port-filename 抛 type-error
  (check-catch 'type-error (port-filename p))
)

;; ---- 非端口参数：type-error ----

(check-catch 'type-error (port-line-number 123))
(check-catch 'type-error (port-line-number "abc"))
(check-catch 'type-error (port-line-number 'foo))
(check-catch 'type-error (port-line-number (inlet)))

(check-catch 'type-error (port-filename 123))
(check-catch 'type-error (port-filename "abc"))
(check-catch 'type-error (port-filename 'foo))
(check-catch 'type-error (port-filename (inlet)))

;; ---- 方法分派：openlet 上定义同名方法 ----

(define o-line-number (openlet (inlet 'port-line-number (lambda args 33))))
(check (port-line-number o-line-number) => 33)

(define o-filename (openlet (inlet 'port-filename (lambda args "custom"))))
(check (port-filename o-filename) => "custom")

(check-report)
