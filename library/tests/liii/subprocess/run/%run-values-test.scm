;; %run-values
;; 执行命令并以三个值分别返回标准输出、标准错误和退出码。
;;
;; 语法
;; ----
;; (%run-values command)
;; (%run-values command keyword value ...)
;;
;; 参数
;; ----
;; command : string 或 list
;; 待执行的命令。
;;
;; keyword value ... : 可选
;; 支持 :cwd、:env、:input、:timeout、:stdin、:stdout、:stderr 及对应流模式选项。
;; :input 只接受 string 或 bytevector，其余类型抛 type-error。
;; 显式 :stdin（'guard / 'null / 'discard / 'inherit / 文件路径）不可与
;; :input 同时使用（参数矛盾），抛 value-error；仅 :stdin #f 可配 :input。
;; :stdin 'inherit 真直通宿主 stdin（issue #1816，正向用例见
;; run-stdin-inherit-test.scm）；'pipe 单独使用与上游 <process> 不受
;; run 路径支持，抛 value-error 而非静默忽略。
;;
;; 返回值
;; ----
;; 三个值：stdout、stderr 和 code。
;; 默认捕获标准输出和标准错误，code 为子进程退出码。

(import (liii check) (liii subprocess run))

(check-set-mode! 'report-failed)

(let-values (((out err code)
              (%run-values '("python3"
                             "-c"
                             "import sys; sys.stdout.write('ok')"))
             ) ;
            ) ;
  (check out => "ok")
  (check err => "")
  (check code => 0)
) ;let-values

(let-values (((out err code)
              (%run-values '("python3"
                             "-c"
                             "import sys; sys.stdout.write('out'); sys.stderr.write('err'); sys.exit(3)")
              ) ;%run-values
             ) ;
            ) ;
  (check out => "out")
  (check err => "err")
  (check code => 3)
) ;let-values

;; 捕获输出是字节字符串，内嵌 NUL 不得截断后续内容。
(let-values (((out err code)
              (%run-values '("python3"
                             "-c"
                             "import sys; sys.stdout.buffer.write(b'A\\x00B'); sys.stderr.buffer.write(b'C\\x00D')")
              ) ;%run-values
             ) ;
            ) ;
  (check out => (string #\A #\nul #\B))
  (check err => (string #\C #\nul #\D))
  (check code => 0)
) ;let-values

;; 回归（缺陷 3）：:stdin 'guard 与 :input 互斥。修复前输入被静默丢弃，
;; 子进程读到哨兵字节后反被误报为 'stdin-read（code -3）。
(check-catch 'value-error (%run-values "cat" :stdin 'guard :input "data"))

;; 回归（评审 #1）：其余显式 :stdin 模式 + :input 同样静默丢数据，
;; 必须在派生前统一拒绝；仅 #f / 'pipe 允许搭配 :input。
(for-each (lambda (mode)
            (check-catch 'value-error (%run-values "cat" :stdin mode :input "DATA"))
          ) ;lambda
  '(null discard inherit "/dev/null")
) ;for-each

;; 回归（评审 #3）：:input 非 string/bytevector 必须在派生前报 type-error，
;; 而非被 C++ 静默忽略。
(check-catch 'type-error (%run-values "cat" :input 42))
(check-catch 'type-error (%run-values "cat" :input '("a" "b")))

;; 回归（issue #1816）：'pipe 单独使用在 run 路径无意义（非交互，不建
;; 交互管道），必须派生前显式抛 value-error；'inherit 已真直通宿主
;; stdin，正向直通用例见 run-stdin-inherit-test.scm。上游 <process> 由
;; %normalize-stream-spec 在 allow-process?=#f 下报 type-error 拒绝。
(check-catch 'value-error (%run-values "true" :stdin 'pipe))

;; bytevector 输入与 string 等价（与 process-write-stdin 对齐）。
(let-values (((out err code) (%run-values '(cat) :input (bytevector 65 66 10))))
  (check out => "AB\n")
  (check code => 0)
) ;let-values

;; 回归（#1815）：%run-values 必须在派生前校验 :timeout，非数字报 type-error、
;; 非正数报 value-error，而非静默降级为“无超时”。
(check-catch 'type-error (%run-values '(true) :timeout "abc"))
(check-catch 'value-error (%run-values '(true) :timeout -5))
(check-catch 'value-error (%run-values '(true) :timeout 0))

;; 回归（#1815 C++ 防御）：绕过 Scheme 校验直接调用底层 glue 时，
;; g_subprocess-run-values 仍不得静默跳过非法 timeout。非数字报 type-error、
;; 负数报 value-error；#f / () 视为未设置（无超时），正数正常生效。
(check-catch 'type-error
  (g_subprocess-run-values "true" #f (list) #f "abc" 'inherit #f 'inherit #f #f)
) ;check-catch
(check-catch 'value-error
  (g_subprocess-run-values "true" #f (list) #f -5 'inherit #f 'inherit #f #f)
) ;check-catch
(check
  (let-values (((o e c)
                (g_subprocess-run-values "true" #f (list) #f #f 'inherit #f 'inherit #f #f)
               ) ;
              ) ;
    c
  ) ;let-values
  =>
  0
) ;check

(check-report)
