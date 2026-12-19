;; read-char
;; 从输入端口读取一个字符。
;;
;;
;; 语法
;; ----
;; (read-char)
;; (read-char port)
;;
;; 参数
;; ----
;; port : input-port?
;; 可选，默认为当前输入端口。
;;
;; 返回值
;; ----
;; char? 或 eof-object?
;; 读取的字符，或 EOF 对象。
;;
;; 说明
;; ----
;; 1. 读取后端口位置前进一个字符
;; 2. 到达末尾返回 EOF 对象

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

(let ((p (open-input-string "abc")))
  (check (read-char p) => #\a)
  (check (read-char p) => #\b)
  (check (read-char p) => #\c)
  (check (eof-object? (read-char p)) => #t)
) ;let

(let ((orig (current-input-port)) (p (open-input-string "XY")))
  (set-current-input-port p)
  (check (read-char) => #\X)
  (check (read-char) => #\Y)
  (check (eof-object? (read-char)) => #t)
  (set-current-input-port orig)
) ;let

;; 错误处理：二进制端口不是文本端口
(let ((p (open-input-bytevector (bytevector 65 66))))
  (check-catch 'type-error (read-char p))
) ;let

;; 错误处理：已关闭的端口
(let ((p (open-input-string "abc")))
  (close-input-port p)
  (check-catch 'type-error (read-char p))
) ;let

;; function-port 返回 astral 字符 (#\x1F600) 时，按 UTF-8 编码逐字节返回
;; （见 AGENTS.md「字符与字符串的 Unicode 设计」：string 层按字节字符计数，
;;   astral 字符进入 string 时按其 UTF-8 编码展开为 4 个字节字符）
(let* ((n 0)
       (p
         (open-input-function (lambda (choice) (set! n (+ n 1)) (if (<= n 1) #\x1F600 (eof-object)))
         ) ;open-input-function
       ) ;p
      ) ;
  (check (char->integer (read-char p)) => 240)
  (check (char->integer (read-char p)) => 159)
  (check (char->integer (read-char p)) => 152)
  (check (char->integer (read-char p)) => 128)
  (check (eof-object? (read-char p)) => #t)
) ;let*

;; function-port 返回 BMP 字符 (码点 256 = Ā) 时，按 UTF-8 两字节返回
(let* ((n 0)
       (p
         (open-input-function (lambda (choice)
                                (set! n (+ n 1))
                                (if (<= n 1) (integer->char 256) (eof-object))
                              ) ;lambda
         ) ;open-input-function
       ) ;p
      ) ;
  (check (char->integer (read-char p)) => 196)
  (check (char->integer (read-char p)) => 128)
  (check (eof-object? (read-char p)) => #t)
) ;let*

;; function-port 返回代理区码点 (U+D800) 时，拒绝并报 out-of-range 错误
;; （代理区不是合法 Unicode 标量值，与 codepoint->utf8 行为一致）
(let* ((n 0)
       (p
         (open-input-function (lambda (choice)
                                (set! n (+ n 1))
                                (if (<= n 1) (integer->char 55296) (eof-object))
                              ) ;lambda
         ) ;open-input-function
       ) ;p
      ) ;
  (check-catch 'out-of-range (read-char p))
) ;let*

(check-report)
