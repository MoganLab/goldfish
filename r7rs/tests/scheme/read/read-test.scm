;; read
;; 从当前输入端口或指定输入端口中读取一个完整的 Scheme datum。
;;
;; 语法
;; ----
;; (read)
;; (read port)
;;
;; 参数
;; ----
;; port : input-port? 可选
;;   输入端口。省略时，从当前输入端口读取。
;;
;; 返回值
;; ----
;; any
;;   读取到的 datum。若输入已结束，则返回 EOF 对象。
;;
;; 描述
;; ----
;; 1. `read` 会按 Scheme 语法解析文本输入。
;; 2. 可以读取数字、布尔值、字符串、符号、列表等数据。
;; 3. 每次调用只消费一个完整 datum。
;; 4. 输入端口为空时，返回 EOF 对象。
;;
;; 错误处理
;; --------
;; type-error
;;   当 `port` 不是输入端口时抛出。
;; read-error
;;   当输入不是合法的 Scheme datum 时抛出。

(import (liii check) (scheme read))
(check-set-mode! 'report-failed)

(check-true (procedure? read))
(check (with-input-from-string "123" (lambda () (read))) => 123)
(check
  (with-input-from-string "1 2" (lambda () (list (read) (read))))
  =>
  '(1 2)
) ;check
(check (with-input-from-string "#t" (lambda () (read))) => #t)
(check
  (let ((port (open-input-string "\"goldfish\"")))
    (read port)
  ) ;let
  =>
  "goldfish"
) ;check
(check
  (let ((port (open-input-string "hello-world")))
    (read port)
  ) ;let
  =>
  'hello-world
) ;check
(check
  (let ((port (open-input-string "(1 2 (3 4))")))
    (read port)
  ) ;let
  =>
  '(1 2 (3 4))
) ;check
(check
  (let ((port (open-input-string "()")))
    (read port)
  ) ;let
  =>
  '()
) ;check
(check-true
  (let ((port (open-input-string "")))
    (eof-object? (read port))
  ) ;let
) ;check-true
(check-catch 'type-error (read 123))

;; 符号驻留（interning）：重复读取同名符号必须 eq?
(check-true
  (eq? (with-input-from-string "define" (lambda () (read))) 'define)
) ;check-true
(check-true
  (eq? (with-input-from-string "abc" (lambda () (read)))
    (with-input-from-string "abc" (lambda () (read)))
  ) ;eq?
) ;check-true
;; 长度恰好为 8 的符号（短符号哈希的边界）
(check-true
  (eq? (with-input-from-string "abcdefgh" (lambda () (read))) 'abcdefgh)
) ;check-true
;; 长度为 9 的符号（超出短符号范围）
(check-true
  (eq? (with-input-from-string "abcdefghi" (lambda () (read))) 'abcdefghi)
) ;check-true
;; 名字前 8 字节相同、后续不同的长符号不能混淆
(check-true
  (not
    (eq? (with-input-from-string "abcdefghi1" (lambda () (read)))
      (with-input-from-string "abcdefghi2" (lambda () (read)))
    ) ;eq?
  ) ;not
) ;check-true
;; 单字符符号
(check-true
  (eq? (with-input-from-string "a" (lambda () (read))) 'a)
) ;check-true
;; 短名字数字/符号边界：数字仍按数字解析，"+"/"-"仍是符号
(check (with-input-from-string "42" (lambda () (read))) => 42)
(check-true
  (eq? (with-input-from-string "+" (lambda () (read))) '+)
) ;check-true
(check-true
  (eq? (with-input-from-string "-" (lambda () (read))) '-)
) ;check-true
;; 高重复读取后符号驻留仍然正确（压测符号缓存）
(check-true
  (let loop
    ((i 0) (ok #t))
    (if (>= i 100)
      ok
      (loop (+ i 1)
        (and ok (eq? (with-input-from-string "lambda" (lambda () (read))) 'lambda))
      ) ;loop
    ) ;if
  ) ;let
) ;check-true

;; [1292] R7RS 4.1.2 / 7.1.2: 'datum 读为 (quote datum)，与 Chez Scheme 对齐
(check-true (equal? '(quote a) ''a))
(check (car ''a) => 'quote)
(check (with-input-from-string "'a" read) => '(quote a))
(check-true (equal? '''a '(quote (quote a))))
(check-true (equal? ''(a b) '(quote (a b))))

;; read-error 测试
(check-catch 'read-error (read (open-input-string "(1 2")))

;; R7RS 6.2.1 / 7.1.1 #e (exact) / #i (inexact) 前缀：
;; 默认 mode 未启用 bignum，reader 自行解析 #e/#i 前缀：#i 将数值转为 inexact，
;; #e 将数值转为 exact。此处固化正确的转换结果。
(check (read (open-input-string "#i1")) => 1.0)
(check (read (open-input-string "#I1")) => 1.0)
(check (read (open-input-string "#e3")) => 3)
(check (read (open-input-string "#i1.0")) => 1.0)
(check (read (open-input-string "#i3/2")) => 1.5)
(check (read (open-input-string "#i+inf.0")) => +inf.0)

;; R7RS 7.1.1 字符串字面量命名转义：\a \b \t \n \r \" \\
;; 这七个转义缺一不可。此前 reader 缺 \a（alarm, U+0007）分支，
;; 遇到 "\a" 直接报 read-error；此处固化七转义逐个读取的结果。
;; 注：构造待读文本时不能直接写 \a 转义（源文件本身就读不进来），
;; 故用字符码在运行时拼接。
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 97 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  7
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 98 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  8
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 116 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  9
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 110 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  10
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 114 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  13
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 34 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  34
) ;check
(check
  (char->integer
    (string-ref
      (read
        (open-input-string (apply string (map integer->char '(34 92 92 34))))
      ) ;read
      0
    ) ;string-ref
  ) ;char->integer
  =>
  92
) ;check
(check (read (open-input-string "#\\alarm")) => (integer->char 7))

;; R7RS 6.7 / 7.1.1 字符串转义 \x<hex 标量值>;：
;; 反斜杠 x 后到分号为止的整串十六进制是一个 Unicode 标量值，
;; 按字节字符串模型编码为 UTF-8 写入字符串（AGENTS.md 2.5）。
;; 此前 reader 把十六进制按每两位切成字节，导致 \x03BB; 读成 (3 187)
;; 而非 UTF-8 两字节 (206 187)。此处固化标量值语义与 UTF-8 编码。
;; 源串在运行时按字符码拼接，避免源文件本身被 reader 误解析。

(define (%src . codes)
  (apply string (map integer->char codes))
) ;define

;; "\x41;" -> 1 个字节 65（ASCII 范围，UTF-8 单字节）
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 52 49 59 34))))
  ) ;map
  =>
  '(65)
) ;check
;; "\x41;bc" -> "Abc"（R7RS 6.7 示例）
(check
  (string->list (read (open-input-string (%src 34 92 120 52 49 59 98 99 34))))
  =>
  (string->list "Abc")
) ;check
;; "\x00000041;" -> "A"（前导零允许）
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 48 48 48 48 48 48 52 49 59 34)))
    ) ;string->list
  ) ;map
  =>
  '(65)
) ;check
;; "\x03BB;"（U+03BB 希腊小写 λ）-> UTF-8 两字节 (206 187)
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 48 51 66 66 59 34))))
  ) ;map
  =>
  '(206 187)
) ;check
;; "\xFF;"（U+00FF）-> UTF-8 两字节 (195 191)，而非单字节 255
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 70 70 59 34))))
  ) ;map
  =>
  '(195 191)
) ;check
;; "\xA;"（U+000A）-> 单字节 10
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 65 59 34))))
  ) ;map
  =>
  '(10)
) ;check
;; "\x1F700;"（astral）-> UTF-8 四字节 (240 159 156 128)
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 49 70 55 48 48 59 34))))
  ) ;map
  =>
  '(240 159 156 128)
) ;check
;; "\x41bc;"（4 位十六进制）-> U+41BC 的 UTF-8 三字节 (228 134 188)
(check
  (map char->integer
    (string->list (read (open-input-string (%src 34 92 120 52 49 98 99 59 34))))
  ) ;map
  =>
  '(228 134 188)
) ;check
;; 与字符字面量 #\x03BB 语义一致：字符字面量按标量值得到码点 955，
;; 字符串转义 \x03BB; 按同一标量值编码为 UTF-8 两字节 (206 187)。
;; 两条路径此前不一致（字符字面量对、字符串转义错），此处固化一致性。
(check (char->integer #\x03BB) => 955)

;; 错误情形：\x; （空标量值）-> read-error
(check-catch 'read-error (read (open-input-string (%src 34 92 120 59 34))))
;; 错误情形：\x41bx; （标量值中混入非十六进制）-> read-error
(check-catch 'read-error
  (read (open-input-string (%src 34 92 120 52 49 98 120 59 34)))
) ;check-catch
;; 错误情形：\x110000; （超出 Unicode 上界）-> read-error
(check-catch 'read-error
  (read (open-input-string (%src 34 92 120 49 49 48 48 48 48 59 34)))
) ;check-catch
;; 错误情形：\xD800; （代理区码点）-> read-error
(check-catch 'read-error
  (read (open-input-string (%src 34 92 120 68 56 48 48 59 34)))
) ;check-catch

(check-report)
