;; run-pipe :input 与超时归因回归
;; run-pipe 对宿主 :input、非交互 :stdin 'pipe、超时归因与 :input 完整性的
;; 边界行为回归测试（从 run-pipe-test.scm 拆出以控制文件行数）。
;;
;; 语法
;; ----
;; (run-pipe command ...)
;; (run-pipe command ... keyword value ...)
;;
;; 参数
;; ----
;; command ... : 多个命令，串联为管道。
;;
;; keyword value ... : 可选
;; :input — 写入首级 stdin 的字符串/字节向量，由独立写线程异步写入。
;; :stdin — 首级输入来源；'pipe 须配 :input，否则派生前抛 value-error。
;; :timeout — 超时秒数，超时归因第一个仍存活的级并带上其 stderr。
;;
;; 返回值
;; ----
;; (either process-error string)
;; 成功返回 Right（末级输出）；失败/超时/截断返回 Left(process-error)。
;;
;; 说明
;; ----
;; - 大 :input（超过管道缓冲区）不得死锁，:timeout 必须生效。
;; - 无 :input 的 :stdin 'pipe 非交互语义，派生前抛 value-error。
;; - 超时归因第一个仍存活的级，并带上已捕获的 stderr。
;; - :input 被截断（首级提前退出 EPIPE）时返回 Left 而非静默成功。

(import (scheme base)
  (scheme process-context)
  (scheme time)
  (liii check)
  (liii either)
  (liii os)
  (liii string)
  (liii subprocess)
  (liii time)
) ;import

(check-set-mode! 'report-failed)

;; 回归：宿主提供的 :input 超过管道缓冲区（64KB）不得死锁，:timeout 必须生效。
;; 此前 %pipe-spawn-all 在首级派生后、后续级派生前同步阻塞写 stdin，首级
;; stdout 无人排空即互相等待，:timeout 尚未开始计时，400KB 输入永久挂死。
;; 现 :input 交给 process-spawn 的独立写线程异步写入，run-pipe 主循环排空
;; 末级 stdout，写线程与主循环互不阻塞。
(when (os-windows?)
  (let ((res (run-pipe '(cat) :input (make-string 400000 #\x) :timeout 20)))
    (check (either-right? res) => #t)
    (check (string-length (to-right res)) => 400000)
  ) ;let
  (let ((res (run-pipe '(cat) '(wc "-c") :input (make-string 400000 #\x) :timeout 20)))
    (check (either-right? res) => #t)
    (check (string-trim-both (to-right res)) => "400000")
  ) ;let
) ;when

(when (or (os-linux?) (os-macos?))
  (let ((res (run-pipe '(cat) :input (make-string 400000 #\x) :timeout 20)))
    (check (either-right? res) => #t)
    (check (string-length (to-right res)) => 400000)
  ) ;let
) ;when

;; run-pipe 非交互：单独 :stdin 'pipe 会建一条永不写入/关闭的管道，
;; 首级读 stdin 只能等 :timeout（无 :timeout 则无界阻塞），必须派生前拒绝。
(check-catch 'value-error (run-pipe '(cat) :stdin 'pipe))
(check-catch 'value-error (run-pipe '(cat) '(wc "-c") :stdin 'pipe :timeout 5))
(check-catch 'value-error (run-pipe '(cat) :stdin 'pipe :timeout 5))

;; 超时归因：必须报第一个仍存活的级（此前一律报最后一级），并带上已捕获的
;; stderr，而不是空 stderr 的 -1。
(when (or (os-linux?) (os-macos?))
  (let ((res (run-pipe '(sh "-c" "printf boom >&2; sleep 30") '(cat) :timeout 1)))
    (check (either-left? res) => #t)
    (let ((e (to-left res)))
      (check (process-error-code e) => -1)
      (check (process-error-command e) => '(sh "-c" "printf boom >&2; sleep 30"))
      (check (string-contains? (process-error-stderr e) "boom") => #t)
    ) ;let
  ) ;let
) ;when

;; :input 完整性：首级提前退出（EPIPE）时输入被截断，必须报 Left 而非静默成功。
(when (or (os-linux?) (os-macos?))
  (let ((res (run-pipe '(sh "-c" "exit 0") :input (make-string 200000 #\x) :timeout 10))
       ) ;
    (check (either-left? res) => #t)
    (check (string-contains? (process-error-stderr (to-left res)) "truncated")
      =>
      #t
    ) ;check
  ) ;let
) ;when

(check-report)
