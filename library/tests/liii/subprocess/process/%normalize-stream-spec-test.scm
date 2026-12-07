;; %normalize-stream-spec
;; 校验并归一化重定向流规格参数。
;;
;; 语法
;; ----
;; (%normalize-stream-spec caller kw val allowed-symbols default allow-process?)
;;
;; 参数
;; ----
;; caller : symbol 或 string
;; 调用方名称，用于错误提示信息。
;;
;; kw : keyword 或 symbol
;; 参数关键字名称（如 :stdin、:stdout、:stderr）。
;;
;; val : any
;; 待校验的重定向规格值（#f、path、string 或 symbol）。
;;
;; allowed-symbols : list
;; 允许的符号列表（例如 '(:pipe :inherit :null)）。
;;
;; default : any
;; 当 val 为 #f 时返回的默认值。
;;
;; allow-process? : boolean
;; 为 #t 时允许 val 为上游 process（仅 :stdin 支持），错误消息随之调整；
;; 为 #f 时 process 入参抛 type-error。
;;
;; 返回值
;; ------
;; string、symbol 或 default
;; 归一化后的流规格配置。
;;
;; 说明
;; ----
;; - 若 val 为 #f，返回 default。
;; - 若 val 为 path 对象，转换为其字符串路径表示。
;; - 若 val 为 string，直接返回原字符串。
;; - 若 val 为 symbol，必须在 allowed-symbols 列表中，否则抛出 value-error。
;; - 当 allow-process? 为 #t 时，process 入参原样返回。
;; - 若 val 为其他不受支持的类型，抛出 type-error。

(import (liii check) (liii path) (liii subprocess process))

(check-set-mode! 'report-failed)

;; val 为 #f 时返回 default（:stdin 路径，allow-process? = #t）
(check (%normalize-stream-spec 'spawn :stdin #f '(:pipe :inherit) :pipe #t)
  =>
  :pipe
) ;check

;; string 直接原样返回（:stdout 路径，allow-process? = #f）
(check (%normalize-stream-spec 'spawn
         :stdout "/tmp/out.log"
         '(:pipe :inherit)
         :inherit #f
       ) ;%normalize-stream-spec
  =>
  "/tmp/out.log"
) ;check

;; path 对象转换为 string
(let ((p (path "err.log")))
  (check (%normalize-stream-spec 'spawn :stderr p '(:pipe :null) :null #f)
    =>
    (path->string p)
  ) ;check
) ;let

;; symbol 在 allowed-symbols 列表中时直接返回
(check (%normalize-stream-spec 'spawn :stdin :pipe '(:pipe :inherit :null) :inherit #t)
  =>
  :pipe
) ;check
(check (%normalize-stream-spec 'spawn
         :stdout :inherit
         '(:pipe :inherit :null)
         :pipe #f
       ) ;%normalize-stream-spec
  =>
  :inherit
) ;check

;; allow-process? = #t 时上游 process 原样返回（仅 :stdin 支持）
(let ((src (process-spawn '(cat) :stdout 'pipe)))
  (check (%normalize-stream-spec 'spawn :stdin src '(:pipe) :pipe #t) => src)
  (process-close src)
  (process-wait src 2000)
) ;let

;; allow-process? = #f 时 process 入参抛 type-error（:stdout / :stderr 不接受进程）
(check-catch 'type-error
  (let ((src (process-spawn '(cat) :stdout 'pipe)))
    (%normalize-stream-spec 'spawn :stdout src '(:pipe) :pipe #f)
  ) ;let
) ;check-catch
(check-catch 'type-error
  (let ((src (process-spawn '(cat) :stdout 'pipe)))
    (%normalize-stream-spec 'spawn :stderr src '(:pipe) :pipe #f)
  ) ;let
) ;check-catch

;; symbol 不在 allowed-symbols 中时抛出 value-error
(check-catch 'value-error
  (%normalize-stream-spec 'spawn
    :stdin :invalid-sym
    '(:pipe :inherit :null)
    :pipe #t
  ) ;%normalize-stream-spec
) ;check-catch

;; 其他非法类型抛出 type-error
(check-catch 'type-error
  (%normalize-stream-spec 'spawn :stdout 12345 '(:pipe :inherit) :pipe #f)
) ;check-catch
(check-catch 'type-error
  (%normalize-stream-spec 'spawn :stdout #t '(:pipe :inherit) :pipe #f)
) ;check-catch
(check-catch 'type-error
  (%normalize-stream-spec 'spawn :stdout '("out.log") '(:pipe :inherit) :pipe #f)
) ;check-catch

(check-report)
