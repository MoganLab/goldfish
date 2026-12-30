;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

(define-library (liii go internal scheduler)
  (import (scheme base)
    (scheme case-lambda)
    (liii hash-table)
    (liii queue)
    (liii go internal channel)
  ) ;import
  (export make-context make-timeout-context context? context-done?
    context-cancel! context-channel spawn-fiber fiber-yield!
    fiber-scheduler-run! make-fiber-chan fiber-chan? fiber-send! fiber-recv!
    %fiber-chan-send! %fiber-chan-recv! %fiber-chan-send-timeout!
    %fiber-chan-recv-timeout! %fiber-select %set-scheduler-idle-return!
    %run-worker-task %drain-suspended!
  ) ;export
  (begin
    (define-record-type <go-context>
      (%make-context done-chan)
      context?
      (done-chan context-channel)
    ) ;define-record-type

    (define (make-context)
      (%make-context (make-chan 1))
    ) ;define

    (define (context-done? ctx)
      (chan-closed? (context-channel ctx))
    ) ;define

    (define (context-cancel! ctx)
      (when (not (context-done? ctx))
        (chan-close! (context-channel ctx))
      ) ;when
    ) ;define

    (define (make-timeout-context ms)
      ;; 使用 C++ 定时器到期关闭 done channel，不占用 worker 线程
      (let ((ctx (make-context)))
        (g_chan-timeout-close! (context-channel ctx) ms)
        ctx
      ) ;let
    ) ;define

    ;; -----------------------------------------------------------------------
    ;; M:N 混合协程调度器：单 Session 内基于 call/cc 的用户态轻量协程调度引擎
    ;; -----------------------------------------------------------------------

    (define *ready-queue* (make-list-queue (list)))
    (define *scheduler-return* #f)
    ;; 外层调度器返回 continuation 的保存栈：fiber-scheduler-run! 可嵌套
    ;; （worker 任务包 fiber 后，任务体内可再调调度器），收尾逃逸必须只重入
    ;; 最近一次、尚未返回的那层，否则会重入已结束的调度导致代码重放
    (define *scheduler-return-stack* '())
    (define *suspended-fibers* 0)
    ;; M:N 阶段二：真 channel 挂起的跨线程唤醒
    (define *gate* (g_make-gate))
    (define *watch-thunks* (make-hash-table))
    (define *next-watch-id* 0)
    (define *real-chan-suspended* 0)
    ;; 空闲策略：#t（默认，主会话）无可运行 fiber 且有真 channel 挂起时 park 等待；
    ;; #f（worker 会话）改为返回调用方，不阻塞物理线程，事件延迟到下次进入调度器
    (define *scheduler-idle-park* #t)

    (define (%set-scheduler-idle-return!)
      ;; worker 会话初始化时调用：调度器空闲时返回 C++ 层，永不 park
      (set! *scheduler-idle-park* #f)
    ) ;define

    (define (enqueue-fiber! thunk)
      (list-queue-add-back! *ready-queue* thunk)
    ) ;define

    (define (%gate-dispatch! id)
      ;; 唤醒登记在 id 上的挂起 fiber。thunk 调用 k 后控制流切走，不再返回，
      ;; 因此本函数返回仅发生在找不到 watcher（防御路径）的情形
      (let ((thunk (hash-table-ref *watch-thunks* id)))
        (if thunk (begin (hash-table-set! *watch-thunks* id #f) (thunk)))
      ) ;let
    ) ;define

    (define (schedule-next!)
      (if (list-queue-empty? *ready-queue*)
        (cond
         ((> *real-chan-suspended* 0)
          ;; 有 fiber 挂在真 channel 上：唤醒可能来自其他线程，先非阻塞 drain gate
          (let ((id (g_gate-try-wait *gate*)))
            (if (integer? id)
              (begin
                (%gate-dispatch! id)
                (schedule-next!)
              ) ;begin
              (if *scheduler-idle-park*
                ;; 主会话：物理挂起等待新事件（保持既有行为）
                (begin
                  (%gate-dispatch! (g_gate-wait *gate*))
                  (schedule-next!)
                ) ;begin
                ;; worker 会话：返回 C++ 层继续取下一个任务，事件延迟消费
                (if *scheduler-return* (*scheduler-return* #t) #f)
              ) ;if
            ) ;if
          ) ;let
         ) ;
         ((> *suspended-fibers* 0)
          ;; 就绪队列空且仅存在 fiber-chan 挂起：全体死锁，报错而非静默退出
          (let ((n *suspended-fibers*))
            (set! *suspended-fibers* 0)
            (set! *scheduler-return* #f)
            (error 'deadlock "all fibers are blocked on channel operations" n)
          ) ;let
         ) ;
         (else (if *scheduler-return* (*scheduler-return* #t) #f))
        ) ;cond
        (let ((next-thunk (list-queue-front *ready-queue*)))
          (list-queue-remove-front! *ready-queue*)
          (next-thunk)
        ) ;let
      ) ;if
    ) ;define

    (define (spawn-fiber thunk)
      (enqueue-fiber! (lambda () (thunk) (schedule-next!)))
    ) ;define

    (define (fiber-yield!)
      (call/cc
        (lambda (k) (enqueue-fiber! (lambda () (k #t))) (schedule-next!))
      ) ;call/cc
    ) ;define

    (define (fiber-scheduler-run!)
      ;; 进入时保存外层返回 continuation；call/cc 无论从正常调度结束还是收尾
      ;; 逃逸（(*scheduler-return* #t)）返回，都顺序执行下方的恢复代码，把
      ;; *scheduler-return* 还给外层调度。不能用 dynamic-wind：s7 的 wind after
      ;; 在 continuation 逃逸重入时不执行。deadlock 走 error 逃逸（longjmp），
      ;; 不经过恢复代码，由 schedule-next! 的 deadlock 分支显式清理
      (set! *scheduler-return-stack*
        (cons *scheduler-return* *scheduler-return-stack*)
      ) ;set!
      (let ((r (call/cc (lambda (exit-k) (set! *scheduler-return* exit-k) (schedule-next!)))
            ) ;r
           ) ;
        (set! *scheduler-return* (car *scheduler-return-stack*))
        (set! *scheduler-return-stack* (cdr *scheduler-return-stack*))
        r
      ) ;let
    ) ;define

    (define-record-type <fiber-chan>
      (%make-fiber-chan buffer waiting-receivers)
      fiber-chan?
      (buffer %fch-buf %fch-set-buf!)
      (waiting-receivers %fch-recv %fch-set-recv!)
    ) ;define-record-type

    (define (make-fiber-chan)
      (%make-fiber-chan (make-list-queue (list)) (make-list-queue (list)))
    ) ;define

    (define (fiber-send! fch val)
      (let ((recv-waiters (%fch-recv fch)))
        (if (list-queue-empty? recv-waiters)
          (list-queue-add-back! (%fch-buf fch) val)
          (let ((receiver-k (list-queue-front recv-waiters)))
            (list-queue-remove-front! recv-waiters)
            (set! *suspended-fibers* (- *suspended-fibers* 1))
            (enqueue-fiber! (lambda () (receiver-k val)))
          ) ;let
        ) ;if
      ) ;let
      (fiber-yield!)
    ) ;define

    (define (fiber-recv! fch)
      (let ((buf (%fch-buf fch)))
        (if (list-queue-empty? buf)
          (call/cc (lambda (k)
                     (list-queue-add-back! (%fch-recv fch) k)
                     (set! *suspended-fibers* (+ *suspended-fibers* 1))
                     (schedule-next!)
                   ) ;lambda
          ) ;call/cc
          (let ((val (list-queue-front buf)))
            (list-queue-remove-front! buf)
            val
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    ;; -----------------------------------------------------------------------
    ;; 真 channel 的 fiber 版操作（库内部，不导出）：挂起协程而非阻塞物理线程，
    ;; 是 chan-recv!/chan-send! 无 timeout 形态的实现。
    ;; 唤醒来源可以是同会话 fiber、其他 worker 线程或 C++ 定时器
    ;; -----------------------------------------------------------------------

    (define (fiber-suspend-on! register-watch . reused-id)
      ;; register-watch : (lambda (id tag) ...) 执行原子 try-or-watch，
      ;; 返回非 tag 表示立即完成，返回 tag 表示已登记 watcher。
      ;; reused-id：唤醒后重试时复用原 id——send 侧的 fiber↔fiber 交接
      ;; （recv watcher 直接取走载荷）按 id 记账完成状态，send 重试以同 id
      ;; 查询确认后才不重发载荷
      (let* ((id (if (null? reused-id) *next-watch-id* (car reused-id)))
             (tag (gensym "watch"))
             (result (register-watch id tag))
            ) ;
        (if (not (eq? result tag))
          result
          (begin
            ;; 重试复用旧 id 时不得让 *next-watch-id* 回退，避免与仍在挂起的
            ;; 其它 fiber 的 watcher id 冲突
            (when (> (+ id 1) *next-watch-id*)
              (set! *next-watch-id* (+ id 1))
            ) ;when
            (call/cc
              (lambda (k)
                (set! *real-chan-suspended* (+ *real-chan-suspended* 1))
                (hash-table-set! *watch-thunks*
                  id
                  (lambda () (set! *real-chan-suspended* (- *real-chan-suspended* 1)) (k #t))
                ) ;hash-table-set!
                (schedule-next!)
              ) ;lambda
            ) ;call/cc
            ;; 被唤醒后重试整个操作（就绪事件可能被竞争者抢先消费），复用 id
            (fiber-suspend-on! register-watch id)
          ) ;begin
        ) ;if
      ) ;let*
    ) ;define

    (define (%fiber-chan-recv! ch)
      ;; 真 channel 的 fiber 版接收：挂起协程而非阻塞物理线程
      (fiber-suspend-on! (lambda (id tag) (g_chan-recv-or-watch! ch *gate* id tag)))
    ) ;define

    (define (%fiber-chan-send! ch val)
      ;; 真 channel 的 fiber 版发送：挂起协程而非阻塞物理线程
      (fiber-suspend-on! (lambda (id tag) (g_chan-send-or-watch! ch val *gate* id tag))
      ) ;fiber-suspend-on!
    ) ;define

    (define (%fiber-select recv-chs send-pairs timeout-ms)
      ;; select 执行入口：else（timeout-ms = 0）或非调度器上下文走非阻塞/同步 g_select；
      ;; 其余在 fiber 内挂起协程而不阻塞物理线程，超时由 GoTimer 回调裁决唤醒。
      ;; g_select-op / g_select-poll! 返回 (op) 表示已登记需继续挂起。
      (if (or (= timeout-ms 0) (not *scheduler-return*))
        (g_select recv-chs send-pairs timeout-ms)
        (let loop
          ((op #f))
          ;; 每轮挂起使用全新的 watcher id：select 的唤醒通知不是一次性 watcher
          ;; （就绪、配对都可能 fire），滞留在 gate 中的旧 id 事件不会命中任何
          ;; 新 watcher，杜绝历史事件重入已运行的 continuation。
          (let* ((id *next-watch-id*)
                 (res (if op
                        (g_select-poll! (car op) *gate* id)
                        (g_select-op recv-chs send-pairs timeout-ms *gate* id)
                      ) ;if
                 ) ;res
                ) ;
            (if (not (pair? res))
              res
              (begin
                (set! *next-watch-id* (+ id 1))
                (call/cc
                  (lambda (k)
                    (set! *real-chan-suspended* (+ *real-chan-suspended* 1))
                    (hash-table-set! *watch-thunks*
                      id
                      (lambda ()
                        (hash-table-set! *watch-thunks* id #f)
                        (set! *real-chan-suspended* (- *real-chan-suspended* 1))
                        (k #t)
                      ) ;lambda
                    ) ;hash-table-set!
                    (schedule-next!)
                  ) ;lambda
                ) ;call/cc
                (loop res)
              ) ;begin
            ) ;if
          ) ;let*
        ) ;let
      ) ;if
    ) ;define

    (define (%fiber-chan-send-timeout! ch val timeout-ms)
      ;; 带 timeout 发送：复用单分支 select 的协程挂起与超时裁决，
      ;; 命中发送分支返回 #t，超时返回 #f，关闭由 select 抛 value-error。
      (let ((res (%fiber-select '() (list (cons ch val)) timeout-ms)))
        (if res #t #f)
      ) ;let
    ) ;define

    (define (%fiber-chan-recv-timeout! ch timeout-ms default-val)
      ;; 带 timeout 接收：命中接收分支返回载荷（关闭时返回 eof-object），
      ;; 超时未命中时返回 default-val。
      (let ((res (%fiber-select (list ch) '() timeout-ms)))
        (if res (vector-ref res 2) default-val)
      ) ;let
    ) ;define

    ;; worker 会话的任务执行入口：把任务包成 fiber 推进就绪队列并运行调度器。
    ;; 调度器空闲（无可运行 fiber）时返回，挂起的 fiber 留在会话，由后续任务
    ;; 再次进入调度器时经 gate 事件唤醒（任务级阻塞）。外层 catch 兜住
    ;; deadlock 等调度器错误。必须是【源码定义】而非 C 层拼接的同构表达式：
    ;; C 拼装表达式走求值器通用路径，其 continuation 栈布局与源码路径不同，
    ;; 收尾 ((*scheduler-return* v)) 逃逸恢复时 op 错位，参数会被误传入 list-ref
    (define (%run-worker-task thunk err-handler)
      (catch #t (lambda () (spawn-fiber thunk) (fiber-scheduler-run!)) err-handler)
    ) ;define

    (define (%drain-suspended!)
      ;; worker 空闲（gate fire 空唤醒）时消费 gate 事件：有真 channel 挂起或
      ;; 就绪 fiber 才进入调度器，唤醒挂起 fiber；fiber-chan-only 挂起不进入，
      ;; 避免误报 deadlock（那是新任务进入调度器时的检查）
      (if (or (> *real-chan-suspended* 0) (not (list-queue-empty? *ready-queue*)))
        (fiber-scheduler-run!)
        #f
      ) ;if
    ) ;define

  ) ;begin
) ;define-library
