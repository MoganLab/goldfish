;; run :stdin 'inherit
;; run / run-either / %run-values 的 :stdin 'inherit 真直通宿主 stdin。
;;
;; 语法
;; ----
;; (run command :stdin 'inherit)
;; (run-either command :stdin 'inherit)
;; (%run-values command :stdin 'inherit)
;;
;; 参数
;; ----
;; command : string 或 list
;; 待执行的命令。
;; :stdin 'inherit : symbol
;; 子进程 stdin 直连宿主 stdin（与 run-pipe / process-spawn 的 'inherit
;; 语义一致，issue #1816）。此前 run 路径静默忽略该选项，后曾短暂改为
;; 抛 value-error；现由 C++ 侧把父进程 STDIN 句柄传给子进程实现真直通。
;; 'pipe 单独使用与上游 <process> 仍被拒绝（run 非交互，属 run-pipe 职责）。
;;
;; 返回值
;; ----
;; run 返回退出码；run-either 返回 either；%run-values 返回三值。
;; 子进程从宿主 stdin 读到的数据经 :stdout 'capture 捕获后可断言。

(import (scheme process-context)
  (liii check)
  (liii either)
  (liii os)
  (liii string)
  (liii subprocess)
  (liii subprocess run)
) ;import

(check-set-mode! 'report-failed)

;; 'pipe 单独使用仍必须在派生前拒绝（run 非交互，不建交互管道）。
(check-catch 'value-error (%run-values "true" :stdin 'pipe))
(check-catch 'value-error (run-either "true" :stdin 'pipe))
(check-catch 'value-error (run "true" :stdin 'pipe))

;; 'inherit 与 :input 参数矛盾，必须在派生前拒绝。
(check-catch 'value-error (%run-values "cat" :stdin 'inherit :input "x"))

;; 正向直通验证：外层 gf 的 stdin 由测试 runner 提供（不可依赖），
;; 故经 %run-values :input 给内层 gf 喂数据；内层 run 的 :stdin 'inherit
;; 应把这份数据直通给 cat，再经 capture 回传供断言。
;; 修复前内层 'inherit 被静默忽略（Windows 上 cat 读不到数据）或抛
;; value-error（拒绝阶段），out 均为空。
(let* ((gf-path (car (command-line)))
       (payload "inherit-payload-1816")
       (inner-code (string-append "(import (liii subprocess) (liii subprocess run))"
                     " (let-values (((out err code)"
                     " (%run-values '(cat) :stdin 'inherit :timeout 30)))"
                     " (display out))"
                   ) ;string-append
       ) ;inner-code
      ) ;
  (let-values (((out err code)
                (%run-values (list gf-path "eval" inner-code) :input payload :timeout 60)
               ) ;
              ) ;
    (check code => 0)
    (check (string-contains? out payload) => #t)
  ) ;let-values
) ;let*

;; run-either 入口同样直通：内层用 run-either，成功 right 携带 stdin 数据。
(let* ((gf-path (car (command-line)))
       (payload "either-inherit-1816")
       (inner-code (string-append "(import (liii subprocess) (liii either))"
                     " (display (to-right (run-either '(cat)"
                     " :stdin 'inherit :timeout 30)))"
                   ) ;string-append
       ) ;inner-code
      ) ;
  (let-values (((out err code)
                (%run-values (list gf-path "eval" inner-code) :input payload :timeout 60)
               ) ;
              ) ;
    (check code => 0)
    (check (string-contains? out payload) => #t)
  ) ;let-values
) ;let*

(check-report)
