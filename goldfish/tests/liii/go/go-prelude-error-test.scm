;; spawn-task/source
;; worker 前导 import 失败同样通过结果 channel 回传，不绕过错误协议直接写 stderr。
;; 前导 import 发生在目标函数执行之前，目标任务内的 catch 无法处理此错误。
;;
;; 语法
;; ----
;; (spawn-task/source src env args ch)
;;
;; 参数
;; ----
;; src : list | symbol
;; 过程源码表达式（lambda 列表，或解析为过程的全局符号）。
;; env : let
;; 自由变量捕获环境（通常是定义点的 funclet 或其派生 inlet）。
;; args : list
;; 传给过程的参数列表，元素须为可序列化的数据。
;; ch : channel
;; 结果 channel，任务结束（含前导 import 失败）后收到恰好一个结果对象。
;;
;; 返回值
;; ----
;; unspecified；前导失败时 channel 收到 (error tag args)，目标任务不会执行。

(import (liii check) (liii go))

(check-set-mode! 'report-failed)

;; 前导 import 在外层 catch 内执行：结果 channel 必须收到 io-error。
(let ((ch (make-chan 1)))
  (spawn-task/source '(lambda ()
                        (import (gfcode missing-prelude-library))
                        'not-run)
    (rootlet)
    '()
    ch
  ) ;spawn-task/source
  (let ((result (chan-recv! ch 5000 #f)))
    (check (task-result-error? result) => #t)
    (check (task-result-error-tag result) => 'io-error)
  ) ;let
) ;let

;; 同样的前导错误语义（显式 lambda 形式，等价于旧 go-result 宏的 body）。
(let ((ch (make-chan 1)))
  (spawn-task/source '(lambda ()
                        (import (gfcode another-missing-prelude-library))
                        'not-run)
    (rootlet)
    '()
    ch
  ) ;spawn-task/source
  (let ((result (chan-recv! ch 5000 #f)))
    (check (task-result-error? result) => #t)
    (check (task-result-error-tag result) => 'io-error)
  ) ;let
) ;let

(check-report)
