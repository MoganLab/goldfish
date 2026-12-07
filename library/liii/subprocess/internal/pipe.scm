;;
;; Copyright (C) 2024 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;
(define-library (liii subprocess internal pipe)
  (export %pipe-spawn-all %pipe-close-all %pipe-stderr-mode %pipe-wait-and-read)
  (import (scheme base)
    (scheme time)
    (liii either)
    (liii error)
    (liii subprocess process)
    (liii subprocess process-error)
  ) ;import
  (begin
    ;; 一条管道级：进程、原始命令、已收集的 stderr 块（逆序）。
    ;; 用 record 取代 procs/commands/errs 三条并行位置序列，避免下标漂移把
    ;; stderr 与命令错配；<pipe-stage> 不导出，仅本模块内部使用。
    (define-record-type <pipe-stage>
      (%make-pipe-stage process command)
      %pipe-stage?
      (process %pipe-stage-process)
      (command %pipe-stage-command)
      (stderr %pipe-stage-stderr %pipe-stage-stderr-set!)
    ) ;define-record-type

    ;; 并发管道：先全部派生（首级 stdin 来自宿主，后续级 stdin 直连上一级
    ;; stdout），再统一排空末级输出与各级 stderr。任一级失败/超时/首级
    ;; guarded stdin 被读取时，dynamic-wind 清理会终止并关闭全部成员。
    ;; 首级 stdin 默认 guard：无显式输入时哨兵检测实际读取；后续级 stdin
    ;; 直连上一级 stdout，不受 guard 限制。:stdin 'pipe 仅用于搭配 :input
    ;; （run-pipe 非交互，单独使用在派生前被拒绝）。
    ;; stderr-mode 下推给 process-spawn：inherit/discard 下不建 stderr 管道，
    ;; 无背压也无需 Scheme 侧转发。
    ;; spawned 是调用方持有的可变盒（car 为已派生 <pipe-stage> 逆序表）：
    ;; 每派生成功一个立即写入，中途报错时 dynamic-wind 清理分支才能看到并
    ;; 终止已派生的成员，否则它们成为不受 :timeout 约束的孤儿进程。
    ;; :input 交给 process-spawn 的独立写线程异步写入并关闭写端：此前 Scheme
    ;; 侧同步阻塞写，首级 stdout 此刻无人排空，超过管道缓冲区即互相等待死锁，
    ;; 且 :timeout 尚未开始计时。
    (define (%pipe-spawn-all commands cwd env input stdin stderr-mode spawned)
      (let loop
        ((cmds commands) (previous #f) (first? #t))
        (unless (null? cmds)
          (let* ((command (car cmds))
                 (proc
                   (process-spawn command
                     :cwd cwd
                     :env env
                     :stdin
                     (if first? (or stdin (if input 'pipe 'guard)) previous)
                     :stdout 'pipe
                     :stderr stderr-mode
                     :input  (if first? input #f)
                   ) ;process-spawn
                 ) ;proc
                ) ;
            (let ((stage (%make-pipe-stage proc command)))
              (%pipe-stage-stderr-set! stage '())
              (set-car! spawned (cons stage (car spawned)))
            ) ;let
            (loop (cdr cmds) proc #f)
          ) ;let*
        ) ;unless
      ) ;let
    ) ;define

    ;; 入参是 %pipe-spawn-all 的可变盒；逆序表不影响清理（kill/close 无顺序依赖）。
    (define (%pipe-close-all spawned)
      (for-each
        (lambda (st)
          (let ((p (%pipe-stage-process st)))
            (when (process-alive? p)
              (process-kill-tree p)
            ) ;when
            (process-close p)
          ) ;let
        ) ;lambda
        (car spawned)
      ) ;for-each
    ) ;define

    ;; :stderr 归一化为 process-spawn 的 stderr 模式：'capture（默认，收集，
    ;; 成功丢弃、失败写入 process-error）、'inherit（直通宿主 stderr，shell
    ;; `a | b` 语义，不收集）、'discard（丢弃，不收集）。
    (define (%pipe-stderr-mode stderr)
      (cond ((not stderr) 'pipe)
            ((eq? stderr 'capture) 'pipe)
            ((eq? stderr 'inherit) 'inherit)
            ((eq? stderr 'discard) 'discard)
            (else (value-error "run-pipe: :stderr must be 'capture, 'inherit or 'discard"))
      ) ;cond
    ) ;define

    ;; 非阻塞排空单进程：stdout（若有）与 stderr 各读一轮，stderr 入该级
    ;; record 的 stderr 字段（逆序块），stdout 块逆序返回。poll-io 0 保证不阻塞。
    ;; 返回两个值：stdout 块列表、本轮是否发生 IO 事件（供空闲判定）。
    ;; poll-io 报就绪后 read 仍可能返回 eof-object（就绪/读取竞态），
    ;; 必须丢弃，否则 eof-object 混入块表后 string-append 抛晦涩的 type-error。
    (define (%pipe-drain-once st)
      (let* ((p (%pipe-stage-process st)) (ev (process-poll-io p 0)))
        (when (memq ev '(stderr both))
          (let ((chunk (process-read p :stream 'stderr)))
            (unless (eof-object? chunk)
              (%pipe-stage-stderr-set! st (cons chunk (%pipe-stage-stderr st)))
            ) ;unless
          ) ;let
        ) ;when
        (let ((chunk (and (memq ev '(stdout both)) (process-read p :stream 'stdout))))
          (values
            (if (and chunk (not (eof-object? chunk))) (list chunk) '())
            (if (memq ev '(stdout stderr both)) #t #f)
          ) ;values
        ) ;let
      ) ;let*
    ) ;define

    ;; 非阻塞收集：末级 stdout 入 acc，各级 stderr 入各自 record（逆序块）。
    ;; 返回两个值：累积的 stdout 块、本轮是否发生任何 IO 事件。
    (define (%pipe-collect! stages last-stage acc)
      (let loop
        ((sts stages) (out acc) (active? #f))
        (if (null? sts)
          (values out active?)
          (let-values (((chunks hit?) (%pipe-drain-once (car sts))))
            (loop (cdr sts)
              (if (eq? (car sts) last-stage) (append chunks out) out)
              (or active? hit?)
            ) ;loop
          ) ;let-values
        ) ;if
      ) ;let
    ) ;define

    ;; 末级完成判定：进程退出即进入收尾，不等真实管道 EOF——孙进程
    ;; 继承末级写端时 poll 永不上报挂断，等 EOF 会无限阻塞。收尾用阻塞
    ;; process-read 排空两流：有界性由 C++ fill_buffer 保证（直接子进程
    ;; 已退出且管道无数据即置 EOF），与早级 %pipe-drain-stderr 策略一致。
    (define (%pipe-drain-stream proc stream)
      (let loop
        ((chunks '()))
        (let ((chunk (process-read proc :stream stream)))
          (if (eof-object? chunk) (reverse chunks) (loop (cons chunk chunks)))
        ) ;let
      ) ;let
    ) ;define

    ;; 第一个仍存活的级；全部已退出时返回末级（结算由 %pipe-wait-all 负责）。
    (define (%pipe-alive-stage stages)
      (let loop
        ((sts stages))
        (cond
         ((null? sts) (list-ref stages (- (length stages) 1)))
         ((process-alive? (%pipe-stage-process (car sts))) (car sts))
         (else (loop (cdr sts)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%pipe-done? last-proc)
      (not (process-alive? last-proc))
    ) ;define

    (define (%pipe-remaining-ms deadline)
      (if (not deadline)
        -1
        (let ((rem (/ (* (- deadline (current-jiffy)) 1000) (jiffies-per-second))))
          (if (<= rem 0) 0 (inexact->exact (round rem)))
        ) ;let
      ) ;if
    ) ;define

    ;; 进程已退出后排空剩余 stderr。有界性由 C++ read 的 EOF 判定保证：
    ;; 直接子进程已退出且管道无数据即置 EOF，不受孙进程残留写端影响。
    (define (%pipe-drain-stderr proc)
      (let loop
        ((chunks '()))
        (let ((chunk (process-read proc :stream 'stderr)))
          (if (eof-object? chunk)
            (apply string-append (reverse chunks))
            (loop (cons chunk chunks))
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    ;; 等待单个早级退出：50ms 切片 process-wait 与非阻塞排空交替。
    ;; 等待期间必须持续排空 stderr/stdout——末级已退出后无人消费早级输出，
    ;; 否则早级写满管道缓冲区（64KB）即被背压卡死：有 deadline 时被误报
    ;; 超时（真实退出码与 stderr 丢失），无 deadline 时永久挂死。
    ;; 超时仅在 deadline 到期时判定，不得与单切片未退出（#f）混淆。
    (define (%pipe-wait-one st deadline)
      (let ((p (%pipe-stage-process st)))
        (let loop
          ()
          (let ((rem (%pipe-remaining-ms deadline)))
            (if (and deadline (<= rem 0))
              (process-poll p)
              (let ((code (process-wait p (if (< rem 0) 50 (min rem 50)))))
                (or code (let-values (((chunks hit?) (%pipe-drain-once st))) (loop)))
              ) ;let
            ) ;if
          ) ;let
        ) ;let
      ) ;let
    ) ;define

    ;; 失败/超时统一构造错误：归因到当前级命令，并带上该级已捕获的 stderr。
    ;; 超时不再返回空 stderr 的 -1：调用方需要知道是哪一级、看到了什么。
    (define (%pipe-stage-error code st)
      (from-left
        (make-process-error code
          (apply string-append (reverse (%pipe-stage-stderr st)))
          ""
          (%pipe-stage-command st)
        ) ;make-process-error
      ) ;from-left
    ) ;define

    ;; 结算前把仍存活各级的 stderr 再排空一轮（非阻塞），避免超时丢弃已到达的
    ;; 诊断输出；随后 %pipe-wait-all 统一 kill/等待。
    (define (%pipe-final-drain! stages)
      (for-each
        (lambda (st)
          (when (process-alive? (%pipe-stage-process st))
            (%pipe-drain-once st)
          ) ;when
        ) ;lambda
        stages
      ) ;for-each
    ) ;define

    (define (%pipe-wait-all stages deadline)
      (let loop
        ((sts stages) (failure #f))
        (if (null? sts)
          failure
          (let* ((st (car sts))
                 (p (%pipe-stage-process st))
                 (code (%pipe-wait-one st deadline))
                ) ;
            (cond ((not code)
                   (process-kill-tree p)
                   (process-wait p 500)
                   (or failure (%pipe-stage-error -1 st))
                  ) ;
                  ((zero? code) (loop (cdr sts) failure))
                  (else
                    (let* ((tail (%pipe-drain-stderr p))
                           (text
                             (string-append (apply string-append (reverse (%pipe-stage-stderr st))) tail)
                           ) ;text
                           (err (make-process-error code text "" (%pipe-stage-command st)))
                          ) ;
                      (loop (cdr sts) (or failure (from-left err)))
                    ) ;let*
                  ) ;else
            ) ;cond
          ) ;let*
        ) ;if
      ) ;let
    ) ;define

    ;; 空闲阻塞：末级存活且本轮无任何 IO 事件时对末级做 20ms 阻塞等待，避免
    ;; 主循环空转烧满单核。数据到达或管道挂断时 poll-io 立即返回；两条管道均
    ;; EOF 但进程仍存活时 poll-io 立即返回 'eof，退回 process-wait 阻塞。早级
    ;; 输出下一轮排空，背压延迟有界（≤20ms），不会死锁。
    (define (%pipe-idle-wait last-proc)
      (let ((ev (process-poll-io last-proc 20)))
        (when (eq? ev 'eof)
          (process-wait last-proc 20)
        ) ;when
      ) ;let
    ) ;define

    ;; :input 完整性：写线程异步写入，首级提前退出（EPIPE）时输入会被截断。
    ;; 结算时校验已写入字节数，不得把截断的输入当成成功返回。
    (define (%pipe-input-length input)
      (cond ((string? input) (string-length input))
            ((bytevector? input) (bytevector-length input))
            (else 0)
      ) ;cond
    ) ;define

    (define (%pipe-input-error stages input)
      (let* ((st (car stages))
             (written (process-input-written (%pipe-stage-process st)))
             (expected (%pipe-input-length input))
            ) ;
        (and (< written expected)
          (from-left (make-process-error -1
                       (format #f
                         "run-pipe: :input truncated: ~a of ~a bytes written"
                         written expected
                       ) ;format
                       ""
                       (%pipe-stage-command st)
                     ) ;make-process-error
          ) ;from-left
        ) ;and
      ) ;let*
    ) ;define

    (define (%pipe-wait-and-read stages input timeout)
      (let* ((last-stage (list-ref stages (- (length stages) 1)))
             (last-proc (%pipe-stage-process last-stage))
             (deadline
               (and timeout (+ (current-jiffy) (* timeout (jiffies-per-second))))
             ) ;deadline
            ) ;
        (let loop
          ((out '()))
          (cond
           ((%process-stdin-read? (%pipe-stage-process (car stages)))
            (error 'stdin-read "subprocess read from guarded stdin")
           ) ;
           ((and deadline (>= (current-jiffy) deadline))
            ;; 归因到第一个仍存活的级（此前一律报最后一级，与实际卡住的级
            ;; 无关），并把已收集的 stderr 带上；随后 %pipe-wait-all 统一
            ;; kill/结算，不再另造一份空 stderr 的错误。
            (let ((st (%pipe-alive-stage stages)))
              (%pipe-final-drain! stages)
              (or (%pipe-wait-all stages deadline) (%pipe-stage-error -1 st))
            ) ;let
           ) ;
           (else
             (let-values (((out2 active?) (%pipe-collect! stages last-stage out)))
               (if (%pipe-done? last-proc)
                 (let ((tail-out (%pipe-drain-stream last-proc 'stdout))
                       (tail-err (%pipe-drain-stream last-proc 'stderr))
                      ) ;
                   (%pipe-stage-stderr-set! last-stage
                     (append (reverse tail-err) (%pipe-stage-stderr last-stage))
                   ) ;%pipe-stage-stderr-set!
                   (or (%pipe-input-error stages input)
                     (%pipe-wait-all stages deadline)
                     (from-right (apply string-append (append (reverse out2) tail-out)))
                   ) ;or
                 ) ;let
                 (begin
                   (unless active?
                     (%pipe-idle-wait last-proc)
                   ) ;unless
                   (loop out2)
                 ) ;begin
               ) ;if
             ) ;let-values
           ) ;else
          ) ;cond
        ) ;let
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
