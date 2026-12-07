;; http-post
;; 发送 HTTP POST 请求，返回响应对象。
;;
;; 语法
;; ----
;; (http-post url :params params :data data :headers headers :proxy proxy
;;            :files files :output-file output-file :stream stream
;;            :callback callback :timeout timeout :idle-timeout idle-timeout
;;            :follow-redirects follow-redirects)
;;
;; 参数
;; ----
;; url         : string          - 请求的目标 URL
;; params      : alist (可选)    - 查询参数列表
;; data        : string/alist (可选) - 原始请求体；若配合 files 使用，则表示 multipart 文本字段
;; headers     : alist (可选)    - 请求头列表
;; proxy       : alist (可选)    - 代理配置
;; follow-redirects : boolean (默认 #t) - #f 返回原始重定向响应，不向 Location 发送请求。
;; files       : alist (可选)    - 文件上传配置，触发 multipart/form-data
;; output-file : string (可选)   - stream 模式下将响应体按 chunk 写入本地文件
;; stream      : boolean (可选)  - 启用简单流式模式
;; callback    : procedure (可选)- 按 chunk 处理响应体 (lambda (chunk) ...)
;; timeout     : real? | integer? | #f (可选) - 总时长超时（秒）：整个请求的最长等待时间，到点必中止
;; idle-timeout: real? | integer? | #f (可选) - 空闲超时（秒）：连续 N 秒无有效数据传输则中止，不限制总时长
;;
;; 返回值
;; ----
;; response-object（哈希表，包含 status-code, url, elapsed, text, reason, headers, error-code 等字段）。
;;
;; files 参数结构如下：
;; 简单文件：
;;   '(("upload" . "./upload.txt"))
;;
;; 完整文件描述：
;;   '(("upload" . ((file . "./upload.txt")
;;                  (filename . "fixture.txt")
;;                  (content-type . "text/plain"))))
;;
;; 描述
;; ----
;; POST 请求用于向服务器提交数据。
;; 1. 当 files 为空时，data 按原有语义作为原始请求体处理
;; 2. 当 files 非空时，http-post 自动切换为 multipart/form-data
;;    - data 需为 alist，用作普通表单字段
;;    - files 用作文件字段
;; 3. 当 :stream 为 #t 时，按 chunk 处理响应体
;; 4. 文件上传由 http-post 本身处理，不再提供单独的 multipart POST API
;; 5. 当 data 非空且未指定 headers 时，默认 Content-Type 为 text/plain。
;;
;; timeout 与 idle-timeout 的区别：
;; 1. :timeout 是总时长超时，限制整个请求（含连接阶段）的最长等待时间，到点必中止
;; 2. :idle-timeout 是空闲超时，仅在传输停死（连续 N 秒传输速度低于 1 B/s）时中止，不限制总时长
;; 3. 两者可搭配使用：timeout 兜底总时长，idle-timeout 快速发现挂死且不惩罚慢而健康的传输

(import (liii check)
  (liii http)
  (liii string)
  (liii json)
  (liii subprocess)
  (liii os)
  (scheme file)
  (scheme time)
) ;import

(check-set-mode! 'report-failed)

;; 公开接口 http-post 参数类型测试 (devel/0149.md)
(check-catch 'type-error (http-post 42))
(check-catch 'type-error (http-post #\a))
(check-catch 'type-error (http-post 'invalid))
(check-catch 'type-error (http-post "http://x/" :params 42))
(check-catch 'type-error (http-post "http://x/" :params '(42)))
(check-catch 'type-error (http-post "http://x/" :headers 42))
(check-catch 'type-error (http-post "http://x/" :headers '(42)))
(check-catch 'type-error (http-post "http://x/" :proxy 42))
(check-catch 'type-error (http-post "http://x/" :proxy '(42)))
(check-catch 'type-error (http-post "http://x/" :files 42))
(check-catch 'type-error (http-post "http://x/" :files '(42)))
(check-catch 'type-error (http-post "http://x/" :timeout "5"))
(check-catch 'type-error (http-post "http://x/" :timeout 'fast))
(check-catch 'type-error (http-post "http://x/" :timeout #t))
(check-catch 'type-error (http-post "http://x/" :timeout '()))
(check-catch 'value-error (http-post "http://x/" :timeout 0))
(check-catch 'value-error (http-post "http://x/" :timeout 0.0))
(check-catch 'value-error (http-post "http://x/" :timeout -1))
(check-catch 'value-error (http-post "http://x/" :timeout -0.5))
(check-catch 'type-error (http-post "http://x/" :idle-timeout "5"))
(check-catch 'type-error (http-post "http://x/" :idle-timeout 'fast))
(check-catch 'type-error (http-post "http://x/" :idle-timeout #t))
(check-catch 'type-error (http-post "http://x/" :idle-timeout '()))
(check-catch 'value-error (http-post "http://x/" :idle-timeout 0))
(check-catch 'value-error (http-post "http://x/" :idle-timeout 0.0))
(check-catch 'value-error (http-post "http://x/" :idle-timeout -1))
(check-catch 'value-error (http-post "http://x/" :idle-timeout -0.5))

;; C 层入口 g_http-post 的 files 参数类型测试 (devel/0149.md)
;; files 必须是 part-spec 列表；每个 part-spec 是 (key . value) 组成的 proper list，
;; key 为 string/symbol，value 为 string，否则 C++ 层 s7_car/s7_string 直接解引用导致段错误
(check-catch 'type-error (g_http-post "http://x/" '() "" '() '() 42 #f))
(check-catch 'type-error (g_http-post "http://x/" '() '() '() '() '(#\a) #f))
(check-catch 'type-error
  (g_http-post "http://x/" '() '() '() '() '((#\a . "v")) #f)
) ;check-catch
(check-catch 'type-error
  (g_http-post "http://x/" '() '() '() '() '(("name" . 42)) #f)
) ;check-catch
(check-catch 'type-error
  (g_http-post "http://x/" '() '() '() '() '(("name" "v")) #f)
) ;check-catch
(check-catch 'type-error (g_http-post "http://x/" '() "" '() '() '() #f "5"))
(check-catch 'value-error (g_http-post "http://x/" '() "" '() '() '() #f 0))
(check-catch 'type-error (g_http-post "http://x/" '() "" '() '() '() #f #f "5"))
(check-catch 'value-error (g_http-post "http://x/" '() "" '() '() '() #f #f 0))

(check-catch 'type-error (http-post "http://x/" :follow-redirects 1))
(check-catch 'type-error
  (g_http-post "http://x/" '() "" '() '() '() #f #f #f #f 1)
) ;check-catch

;; 在独立端口统计实际到达重定向目标的请求，不依赖外部 HTTP 服务。
(let* ((stub (if (file-exists? "library/tests/stub_redirect_server.py")
               "library/tests/stub_redirect_server.py"
               "tests/stub_redirect_server.py"
             ) ;if
       ) ;stub
       (proc (process-spawn (list "python3" stub) :stdout 'pipe))
      ) ;
  (dynamic-wind (lambda () #f)
    (lambda ()
      (let ((base (string-append "http://127.0.0.1:" (process-read-line proc))))
        (for-each
          (lambda (status)
            (let* ((url (string-append base "/" (number->string status)))
                   (r (http-post url :data "probe" :follow-redirects #f :timeout 3))
                  ) ;
              (check (r 'status-code) => status)
            ) ;let*
          ) ;lambda
          '(307 308)
        ) ;for-each
        (check ((http-get (string-append base "/count") :timeout 3) 'text) => "0")
        (check ((http-post (string-append base "/307") :data "probe" :timeout 3) 'status-code)
          =>
          200
        ) ;check
        (check ((http-get (string-append base "/count") :timeout 3) 'text) => "1")
      ) ;let
    ) ;lambda
    (lambda () (process-kill proc) (process-wait proc) (process-close proc))
  ) ;dynamic-wind
) ;let*

;; 环境检查
(let ((env (getenv "GOLDFISH_TEST_HTTP")))
  (when (not env)
    (check-report)
    (exit 0)
  ) ;when
) ;let

;; 在当前目录创建上传夹具文件，避免依赖测试运行目录下的资源文件

(define upload-fixture "http-post-upload-fixture.txt")
(call-with-output-file upload-fixture
  (lambda (port) (display "Goldfish multipart upload fixture.\n" port))
) ;call-with-output-file

;; 超时应抛出 http-client-timeout-error 异常
(let* ((t0 (current-second))
       (dt (begin
             (check-catch 'http-client-timeout-error
               (http-post "http://192.0.2.1" :data "payload" :timeout 0.2 :idle-timeout 1)
             ) ;check-catch
             (- (current-second) t0)
           ) ;begin
       ) ;dt
      ) ;
  (check-true (< dt 2.5))
) ;let*



(define simpletex-api-key "你的api-key")



;; 带查询参数的 POST 请求
(let ((r (http-post "https://httpbin.org/post"
           :params '(("key1" . "value1") ("key2" . "value2"))
         ) ;http-post
      ) ;r
     ) ;
  (check-true (string-contains (r 'text) "value1"))
  (check-true (string-contains (r 'text) "value2"))
  (check (r 'status-code) => 200)
  (check (r 'url) => "https://httpbin.org/post?key1=value1&key2=value2")
) ;let

;; 带原始数据的 POST 请求
(let* ((r (http-post "https://httpbin.org/post" :data "This is raw data"))
       (json (string->json (r 'text)))
      ) ;
  (check (r 'status-code) => 200)
  (check (json-ref json "data") => "This is raw data")
) ;let*

;; 通过 :stream #t + :callback 流式处理 POST 响应
(let ((collected '()))
  (let ((r
          (http-post "https://httpbin.org/post"
            :stream  #t
            :params  '(("param1" . "value1"))
            :data    "{\"test\": \"streaming-json\"}"
            :headers '(("Content-Type" . "application/json"))
            :callback
            (lambda (chunk)
              (when (> (string-length chunk) 0)
                (set! collected (cons chunk collected))
              ) ;when
              #t
            ) ;lambda
          ) ;http-post
        ) ;r
       ) ;
    (check-true (hash-table? r))
    (check (r 'status-code) => 200)
    (check-true (> (length collected) 0))
    (let ((response (string-join (reverse collected) "")))
      (check-true (string-contains response "streaming-json"))
      (check-true (string-contains response "value1"))
    ) ;let
  ) ;let
) ;let

;; 通过 :stream #t + :output-file 将 POST 响应按 chunk 写入本地文件
(let* ((output-file "/tmp/goldfish-http-post-download.txt")
       (r (begin
            (when (file-exists? output-file)
              (delete-file output-file)
            ) ;when
            (http-post "https://httpbin.org/post"
              :stream      #t
              :data        "Simple streaming POST test"
              :output-file output-file
            ) ;http-post
          ) ;begin
       ) ;r
      ) ;
  (check-true (hash-table? r))
  (check (r 'status-code) => 200)
  (check-true (file-exists? output-file))
  (let ((body (call-with-input-file output-file (lambda (port) (read-string 4096 port)))
        ) ;body
       ) ;
    (check-true (string-contains body "Simple streaming POST test"))
  ) ;let
  (delete-file output-file)
) ;let*

;; 带文件上传的 POST 请求
(let* ((r
         (http-post "https://httpbin.org/post"
           :data '(("meta" . "multipart-value"))
           :files
           `(("upload"
              (file . ,upload-fixture)
              (filename . "fixture.txt")
              (content-type . "text/plain")))
           :params '(("kind" . "multipart"))
         ) ;http-post
       ) ;r
       (json (string->json (r 'text)))
      ) ;
  (check (r 'status-code) => 200)
  (check (r 'url) => "https://httpbin.org/post?kind=multipart")
  (check (json-ref json "form" "meta") => "multipart-value")
  (check (json-ref json "files" "upload")
    =>
    "Goldfish multipart upload fixture.\n"
  ) ;check
  (check-true (string-contains (json-ref json "headers" "Content-Type") "multipart/form-data")
  ) ;check-true
) ;let*

;; 通过 :stream #t 流式处理 multipart POST 响应
(let ((collected '()))
  (let ((r
          (http-post "https://httpbin.org/post"
            :stream #t
            :data   '(("meta" . "multipart-value"))
            :files
            `(("upload"
               (file . ,upload-fixture)
               (filename . "fixture.txt")
               (content-type . "text/plain")))
            :params '(("kind" . "multipart-stream"))
            :callback
            (lambda (chunk)
              (when (> (string-length chunk) 0)
                (set! collected (cons chunk collected))
              ) ;when
              #t
            ) ;lambda
          ) ;http-post
        ) ;r
       ) ;
    (check-true (hash-table? r))
    (check (r 'status-code) => 200)
    (check-true (> (length collected) 0))
    (let ((response (string-join (reverse collected) "")))
      (check-true (string-contains response "multipart-value"))
      (check-true (string-contains response "Goldfish multipart upload fixture."))
      (check-true (string-contains response "multipart/form-data"))
    ) ;let
  ) ;let
) ;let

(check-catch 'type-error
  (http-post "https://httpbin.org/post"
    :data    '(("meta" . "invalid-header-test"))
    :files   `(("upload" . ,upload-fixture))
    :headers '(("token" . #f))
  ) ;http-post
) ;check-catch

(check-catch 'type-error
  (http-post "https://httpbin.org/post"
    :data  "raw body is not allowed with files"
    :files `(("upload" . ,upload-fixture))
  ) ;http-post
) ;check-catch

(check-catch 'value-error
  (http-post "https://httpbin.org/post"
    :files '(("upload" (filename . "fixture.txt")))
  ) ;http-post
) ;check-catch

;; 直接调用 SimpleTex 官方公式识别接口
(if (or (= (string-length simpletex-api-key) 0)
      (string=? simpletex-api-key "你的api-key")
    ) ;or
  (display "SKIP SimpleTex OCR integration: fill simpletex-api-key in this test file to enable live API assertions.\n"
  ) ;display
  (let* ((r
           (http-post "https://server.simpletex.cn/api/latex_ocr_turbo"
             :headers '(("token" . simpletex-api-key))
             :files
             '(("file"
                (file . "tests/resources/simpletex-formula-a2-b2.png")
                (filename . "simpletex-formula-a2-b2.png")
                (content-type . "image/png")))
           ) ;http-post
         ) ;r
         (json (string->json (r 'text)))
        ) ;
    (check (r 'status-code) => 200)
    (check (json-ref json "status") => #t)
    (check-true (string? (json-ref json "res" "latex")))
    (check-true (> (string-length (json-ref json "res" "latex")) 0))
  ) ;let*
) ;if

;; 流式模式下，非 200 状态码应返回 response hashtable
(let ((r (http-post "https://httpbin.org/status/401"
           :stream   #t
           :callback (lambda (chunk) #t)
         ) ;http-post
      ) ;r
     ) ;
  (check-true (hash-table? r))
  (check (r 'status-code) => 401)
) ;let

(let ((r (http-post "https://httpbin.org/status/403"
           :stream   #t
           :callback (lambda (chunk) #t)
         ) ;http-post
      ) ;r
     ) ;
  (check-true (hash-table? r))
  (check (r 'status-code) => 403)
) ;let

;; 流式模式下，200 状态码也返回 hashtable
(let ((r (http-post "https://httpbin.org/status/200"
           :stream   #t
           :callback (lambda (chunk) #t)
         ) ;http-post
      ) ;r
     ) ;
  (check-true (hash-table? r))
  (check (r 'status-code) => 200)
) ;let

(check-report)
