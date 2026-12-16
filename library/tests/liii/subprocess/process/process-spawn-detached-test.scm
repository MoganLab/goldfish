;; process-spawn :detached
;; process-spawn 的 :detached 关键字：派生驻留子进程。
;;
;; 语法
;; ----
;; (process-spawn command :detached boolean)
;;
;; 参数
;; ----
;; command : string 或 list
;; 可执行命令，同 process-spawn。
;;
;; :detached : boolean，默认 #f
;; #t 时进程生命周期与宿主脱钩：Windows 不创建/不加入 Job Object，
;; 宿主 GC 析构（close_all）只释放句柄、不终止进程；显式 process-kill、
;; process-kill-tree（进程对象或 PID）仍是清理通道。
;;
;; 返回值
;; ----
;; process : 驻留子进程对象，wait/poll/alive? 语义不变。
;;
;; 说明
;; ----
;; 非布尔值抛 type-error；#f 与省略时行为同默认（GC 析构终止未退出进程）。
;; 测试用 pid 文件 + tasklist/kill -0 存活检查验证 GC 后驻留，测完必须清理子进程。
;;
;; Windows Job 逃逸：:detached #t 的子进程以 CREATE_BREAKAWAY_FROM_JOB 派生，
;; 脱离宿主所在的外层 Job Object（如 harness 的 KILL_ON_JOB_CLOSE Job）；
;; 外层 Job 未开放 JOB_OBJECT_LIMIT_BREAKAWAY_OK 时，tbox 既有重试会回退为继承
;; （与不设该 flag 等价）。该行为依赖外层 Job 能力，难以在单元测试中直接验证，
;; 故此处只覆盖“GC 后驻留”，Job 逃逸由 issue #1867 子问题的 tbox patch 保证。

(import (scheme time)
  (liii check)
  (liii either)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (liii time)
) ;import

(check-set-mode! 'report-failed)

(define pid-file
  (string-append (os-temp-dir)
    (string (os-sep))
    "gf-detached-"
    (number->string (current-jiffy))
    ".pid"
  ) ;string-append
) ;define

;; 子进程写 pid 文件后长睡眠；宿主据此判断其是否仍存活。

(define (detached-command seconds)
  (list "python3"
    "-c"
    (string-append "import os,time; f=open(r'"
      pid-file
      "','w'); f.write(str(os.getpid())); f.close(); time.sleep("
      (number->string seconds)
      ")"
    ) ;string-append
  ) ;list
) ;define

(define (wait-for-pid-file seconds)
  (let loop
    ((left seconds))
    (cond ((file-exists? pid-file) #t)
          ((<= left 0) #f)
          (else (sleep 0.1) (loop (- left 0.1)))
    ) ;cond
  ) ;let
) ;define

;; 跨平台存活探测：Windows 用 tasklist CSV 精确比对 PID 列，POSIX 用 kill -0。

(define (pid-alive? pid)
  ;; 探测本身失败（run-either 超时/出错）时返回 'unknown 而非武断的 #f，
  ;; 避免 CI 负载下把探测抖动误判为进程死亡。
  (if (os-windows?)
    (let* ((cmd (string-append "tasklist /FI \"PID eq " (number->string pid) "\" /NH /FO CSV")
           ) ;cmd
           (res (run-either cmd :timeout 10))
           (out (if (either-right? res) (to-right res) (process-error-stdout (to-left res)))
           ) ;out
          ) ;
      (let loop
        ((lines (string-split out #\newline)))
        (and (pair? lines)
          (let ((cols (string-split (car lines) #\,)))
            (or
              (and (>= (length cols) 2)
                (let ((cell (string-trim-both (cadr cols))))
                  (and (>= (string-length cell) 2)
                    (string=? (substring cell 1 (- (string-length cell) 1)) (number->string pid))
                  ) ;and
                ) ;let
              ) ;and
              (loop (cdr lines))
            ) ;or
          ) ;let
        ) ;and
      ) ;let
    ) ;let*
    ;; /bin/sh 内建 kill：不依赖 PATH 中的外部 kill，避免 CI 环境差异
    (let ((code
            (run (list "sh" "-c" (string-append "kill -0 " (number->string pid)))
              :timeout 30
              :stdout  'discard
              :stderr  'discard
            ) ;run
          ) ;code
         ) ;
      (cond ((= code 0) #t)
            ((< code 0) 'unknown)
            (else #f)
      ) ;cond
    ) ;let
  ) ;if
) ;define

(define (child-alive?)
  (and (file-exists? pid-file)
    (let ((pid (string->number (path-read-text pid-file))))
      (and pid (pid-alive? pid))
    ) ;let
  ) ;and
) ;define

;; GC 回收不可达的 process c-object（触发析构 close_all）的时机不保证：
;; s7 解释器栈可能残留临时引用，单次 (gc) 未必立即回收（Windows/Linux
;; 均观察到延迟）。驻留断言用固定观察窗口：只要窗口内进程始终存活，
;; 无论析构是否已发生都成立；对照组的“析构杀进程”断言则轮询等待死亡。

;; 观察窗口内反复 GC + 探活：确认死亡（#f）即失败；'unknown 重试

(define (stays-alive? pid seconds)
  (let loop
    ((left seconds))
    (let ((alive (pid-alive? pid)))
      (cond ((eq? alive #f) #f)
            ((<= left 0) #t)
            (else (gc) (sleep 0.2) (loop (- left 0.2)))
      ) ;cond
    ) ;let
  ) ;let
) ;define

;; 轮询等待进程死亡（GC 回收时机不定）：仅确认死亡（#f）才算成功，
;; 'unknown 继续重试；超时返回 #f

(define (wait-for-death pid seconds)
  (let loop
    ((left seconds))
    (let ((alive (pid-alive? pid)))
      (cond ((eq? alive #f) #t)
            ((<= left 0) #f)
            (else (gc) (sleep 0.2) (loop (- left 0.2)))
      ) ;cond
    ) ;let
  ) ;let
) ;define

(define (cleanup-pid-file)
  (when (file-exists? pid-file)
    (let ((pid (string->number (path-read-text pid-file))))
      (when pid
        (process-kill-tree pid)
      ) ;when
    ) ;let
    (path-unlink pid-file #t)
  ) ;when
) ;define

;; :detached 参数校验：非布尔值拒绝，#f/#t 合法
(check-catch 'type-error (process-spawn '("python3" "-c" "pass") :detached 1))
(check-catch 'type-error
  (process-spawn '("python3" "-c" "pass") :detached "yes")
) ;check-catch
(check-catch 'type-error
  (process-spawn '("python3" "-c" "pass") :detached 'sym)
) ;check-catch

;; 驻留主路径：对象不可达后 GC 析构不杀进程，显式按 PID kill-tree 仍可清理
(cleanup-pid-file)
(let ((pid-box (list #f)))
  (let ((proc (process-spawn (detached-command 60)
                :detached #t
                :stdin    'null
                :stdout   'discard
                :stderr   'discard
              ) ;process-spawn
        ) ;proc
       ) ;
    (check (process? proc) => #t)
    (check (wait-for-pid-file 10) => #t)
    (check (process-alive? proc) => #t)
    (set-car! pid-box (process-pid proc))
    (process-close proc)
  ) ;let
  ;; close 只释放管道，进程仍存活；proc 已不可达，观察窗口内反复 GC，
  ;; 析构（close_all）无论何时发生都不得连坐驻留进程。
  ;; POSIX 上被杀进程变僵尸直到宿主退出才回收，kill -0 对僵尸仍成功，
  ;; 无法区分“驻留存活”与“已死僵尸”，故驻留断言仅在 Windows 执行；
  ;; POSIX 侧驻留语义由 Windows CI 覆盖，这里只验证清理通道不报错。
  (when (os-windows?)
    (check (stays-alive? (car pid-box) 3) => #t)
    (check (child-alive?) => #t)
  ) ;when
  ;; 显式清理通道：按 PID kill-tree（模拟会话退出清理登记表）
  (check (process-kill-tree (car pid-box)) => #t)
  (when (os-windows?)
    (check (wait-for-death (car pid-box) 10) => #t)
  ) ;when
  (path-unlink pid-file #t)
) ;let

;; 对照组：默认（省略 :detached）GC 析构终止未退出进程
(cleanup-pid-file)
(let ((pid-box (list #f)))
  (let ((proc (process-spawn (detached-command 60)
                :stdin  'null
                :stdout 'discard
                :stderr 'discard
              ) ;process-spawn
        ) ;proc
       ) ;
    (check (wait-for-pid-file 10) => #t)
    (check (process-alive? proc) => #t)
    (set-car! pid-box (process-pid proc))
    ;; close 只释放管道不杀进程；但 GC 可能在任意分配点回收不可达对象，
    ;; close 后不再断言存活（避免与 GC 时机竞态），直接进入死亡断言。
    (process-close proc)
  ) ;let
  ;; GC 析构后：Windows 无僵尸，直接断言死亡；POSIX 被杀进程变僵尸，
  ;; kill -0 仍成功，这里只断言反复 GC 不报错且清理通道可用
  ;; （死亡语义由 Windows 侧覆盖）。
  (if (os-windows?)
    (check (wait-for-death (car pid-box) 15) => #t)
    (begin
      (gc)
      (gc)
      (sleep 0.5)
    ) ;begin
  ) ;if
  (cleanup-pid-file)
) ;let

;; :detached #f 显式传入与省略等价
(cleanup-pid-file)
(let ((pid-box (list #f)))
  (let ((proc (process-spawn (detached-command 60)
                :detached #f
                :stdin    'null
                :stdout   'discard
                :stderr   'discard
              ) ;process-spawn
        ) ;proc
       ) ;
    (check (wait-for-pid-file 10) => #t)
    (set-car! pid-box (process-pid proc))
    (process-close proc)
  ) ;let
  (if (os-windows?)
    (check (wait-for-death (car pid-box) 15) => #t)
    (begin
      (gc)
      (gc)
      (sleep 0.5)
    ) ;begin
  ) ;if
  (cleanup-pid-file)
) ;let

;; 驻留进程对象仍可达时，显式 kill-tree 照常终止并回收退出码
(cleanup-pid-file)
(let ((proc (process-spawn (detached-command 60)
              :detached #t
              :stdin    'null
              :stdout   'discard
              :stderr   'discard
            ) ;process-spawn
      ) ;proc
     ) ;
  (check (wait-for-pid-file 10) => #t)
  (check (process-kill-tree proc) => #t)
  (check (process-alive? proc) => #f)
  (let ((ret (process-wait proc 2000)))
    (check (integer? ret) => #t)
  ) ;let
  (process-close proc)
  (path-unlink pid-file #t)
) ;let

;; 自然退出的驻留进程：wait 返回真实退出码
(let ((proc (process-spawn '("python3" "-c" "import sys; sys.exit(3)") :detached #t))
     ) ;
  (check (process-wait proc 5000) => 3)
  (process-close proc)
) ;let

(check-report)
