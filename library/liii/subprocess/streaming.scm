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

(define-library (liii subprocess streaming)
  (export run-streaming run-streaming-chunks)
  ;; (liii string) 必须显式导入：emit! 的 string-null? 若靠全局可见性侥幸解析，
  ;; 在 go 工作会话（按声明的 import 严格重求值）中会成为 unbound variable
  (import (scheme base)
    (scheme time)
    (liii error)
    (liii string)
    (liii subprocess process)
  ) ;import
  (begin

    (define (%current-time-ms)
      (* 1000.0 (/ (current-jiffy) (jiffies-per-second)))
    ) ;define

    (define (%invoke-on-idle on-idle proc idle-secs)
      (let ((ar (car (arity on-idle))))
        (if (= ar 1) (on-idle idle-secs) (on-idle proc idle-secs))
      ) ;let
    ) ;define

    (define (%validate-streaming-opts! on-stdout on-stderr on-idle timeout idle-timeout)
      (when (and on-stdout (not (procedure? on-stdout)))
        (type-error "run-streaming: :on-stdout must be a procedure")
      ) ;when
      (when (and on-stderr (not (procedure? on-stderr)))
        (type-error "run-streaming: :on-stderr must be a procedure")
      ) ;when
      (when (and on-idle (not (procedure? on-idle)))
        (type-error "run-streaming: :on-idle must be a procedure")
      ) ;when
      (when (and timeout (not (real? timeout)))
        (type-error "run-streaming: :timeout must be a real number")
      ) ;when
      (when (and timeout (<= timeout 0))
        (value-error "run-streaming: :timeout must be a positive number")
      ) ;when
      (when (and idle-timeout (not (real? idle-timeout)))
        (type-error "run-streaming: :idle-timeout must be a real number")
      ) ;when
      (when (and idle-timeout (<= idle-timeout 0))
        (value-error "run-streaming: :idle-timeout must be a positive number")
      ) ;when
      (when (and timeout idle-timeout (> idle-timeout timeout))
        (value-error "run-streaming: :idle-timeout cannot be greater than :timeout")
      ) ;when
    ) ;define

    (define (%read-and-dispatch! proc stream callback)
      (let ((line (process-read-line proc :stream stream)))
        (when (and callback (not (eof-object? line)))
          (callback line)
        ) ;when
      ) ;let
    ) ;define

    (define (%drain-stream! proc stream callback)
      (when callback
        (let drain
          ()
          (let ((line (process-read-line proc :stream stream)))
            (when (not (eof-object? line))
              (callback line)
              (drain)
            ) ;when
          ) ;let
        ) ;let
      ) ;when
    ) ;define

    (define (%calc-rem-ms deadline-ms)
      (if (not deadline-ms)
        -1
        (let ((rem (inexact->exact (round (- deadline-ms (%current-time-ms))))))
          (if (<= rem 0) 0 rem)
        ) ;let
      ) ;if
    ) ;define

    (define (%calc-idle-rem-ms idle-timeout idle-secs)
      (if (not idle-timeout)
        -1
        (let ((rem-ms (inexact->exact (round (* (- idle-timeout idle-secs) 1000)))))
          (if (<= rem-ms 0) 0 rem-ms)
        ) ;let
      ) ;if
    ) ;define

    ;; 结算失败（等待超时）时的兜底：强杀进程树、关闭管道并有界回收，返回 #f。
    ;; 调用方拿到 #f 即认为进程已被清理，若只关管道不杀进程就会遗留孤儿进程
    ;; （与 %streaming-loop 的超时分支行为保持一致）。
    (define (%kill-stream-process! proc)
      (process-kill-tree proc)
      (process-close proc)
      (process-wait proc 500)
      #f
    ) ;define

    ;; dynamic-wind 清理分支：on-stdout / on-stderr / on-idle / on-chunk /
    ;; should-abort? 抛异常等非局部退出时子进程仍在运行，必须强杀进程树并关闭
    ;; 管道，否则子进程成为孤儿、管道句柄永不释放。
    ;; 正常路径已结算（进程已退出并回收），此时 kill/close 均为幂等空操作。
    ;; 清理自身不得抛错，否则会掩盖原始异常。
    (define (%cleanup-stream-process! proc)
      (catch #t
        (lambda ()
          (when (process-alive? proc)
            (process-kill-tree proc)
          ) ;when
          (process-close proc)
          (process-wait proc 500)
        ) ;lambda
        (lambda (tag . args) #f)
      ) ;catch
    ) ;define

    (define (%finish-stream-process! proc on-stdout on-stderr rem-ms)
      (%drain-stream! proc 'stdout on-stdout)
      (%drain-stream! proc 'stderr on-stderr)
      (process-close proc)
      ;; 排空输出可能耗时，剩余时间耗尽时进程仍存活：必须强杀进程树，
      ;; 否则返回 #f 却遗留孤儿进程。
      (let ((code (process-wait proc rem-ms)))
        (if code code (%kill-stream-process! proc))
      ) ;let
    ) ;define

    ;; 无回调（stdout/stderr 均 inherit）时仅等待退出码：等待超时必须强杀进程树，
    ;; 不能只关管道就返回 #f，否则调用方以为已清理，实际遗留孤儿进程。
    (define (%wait-stream-process! proc timeout-ms)
      (let ((code (process-wait proc (or timeout-ms -1))))
        (if code (begin (process-close proc) code) (%kill-stream-process! proc))
      ) ;let
    ) ;define

    (define (%streaming-loop proc on-stdout on-stderr on-idle idle-timeout deadline-ms)
      (let loop
        ()
        (let* ((rem-ms (%calc-rem-ms deadline-ms))
               (idle-secs (and (or idle-timeout on-idle) (process-idle-seconds proc)))
               (idle-rem-ms (%calc-idle-rem-ms idle-timeout idle-secs))
              ) ;
          (cond
           ((or (and deadline-ms (<= rem-ms 0)) (and idle-timeout (<= idle-rem-ms 0)))
            (%kill-stream-process! proc)
           ) ;
           (else
             (let* ((poll-timeout
                      (max 1
                        (min 50 (if (>= rem-ms 0) rem-ms 50) (if (>= idle-rem-ms 0) idle-rem-ms 50))
                      ) ;max
                    ) ;poll-timeout
                    (ev (process-poll-io proc poll-timeout))
                   ) ;
               (cond ((eq? ev 'stdout) (%read-and-dispatch! proc 'stdout on-stdout) (loop))
                     ((eq? ev 'stderr) (%read-and-dispatch! proc 'stderr on-stderr) (loop))
                     ((eq? ev 'both)
                      (%read-and-dispatch! proc 'stdout on-stdout)
                      (%read-and-dispatch! proc 'stderr on-stderr)
                      (loop)
                     ) ;
                     ((eq? ev 'eof) (%finish-stream-process! proc on-stdout on-stderr rem-ms))
                     (else
                       (if (and (not (process-alive? proc))
                             (process-eof? proc 'stdout)
                             (process-eof? proc 'stderr)
                           ) ;and
                         (%finish-stream-process! proc on-stdout on-stderr rem-ms)
                         (begin
                           (when on-idle
                             (%invoke-on-idle on-idle proc idle-secs)
                           ) ;when
                           (loop)
                         ) ;begin
                       ) ;if
                     ) ;else
               ) ;cond
             ) ;let*
           ) ;else
          ) ;cond
        ) ;let*
      ) ;let
    ) ;define

    (define (run-streaming command . opts)
      (let ((cwd (%keyword-value :cwd opts #f))
            (env (%keyword-value :env opts #f))
            (on-stdout (%keyword-value :on-stdout opts #f))
            (on-stderr (%keyword-value :on-stderr opts #f))
            (timeout (%keyword-value :timeout opts #f))
            (idle-timeout (%keyword-value :idle-timeout opts #f))
            (on-idle (%keyword-value :on-idle opts #f))
           ) ;
        (%validate-streaming-opts! on-stdout on-stderr on-idle timeout idle-timeout)
        (let* ((capture-out? (or on-stdout idle-timeout on-idle))
               (capture-err? (or on-stderr idle-timeout on-idle))
               (proc (process-spawn command
                       :cwd    cwd
                       :env    env
                       :stdout (if capture-out? 'pipe 'inherit)
                       :stderr (if capture-err? 'pipe 'inherit)
                     ) ;process-spawn
               ) ;proc
               (timeout-ms
                 (if timeout (inexact->exact (round (* timeout 1000))) #f)
               ) ;timeout-ms
               (deadline-ms (if timeout-ms (+ (%current-time-ms) timeout-ms) #f))
              ) ;
          ;; 回调抛异常时子进程仍在运行、管道永不关闭：循环必须由 dynamic-wind
          ;; 保护，清理分支统一强杀进程树并关闭管道。
          (dynamic-wind (lambda () #f)
            (lambda ()
              (if (and (not capture-out?) (not capture-err?))
                (%wait-stream-process! proc timeout-ms)
                (%streaming-loop proc on-stdout on-stderr on-idle idle-timeout deadline-ms)
              ) ;if
            ) ;lambda
            (lambda () (%cleanup-stream-process! proc))
          ) ;dynamic-wind
        ) ;let*
      ) ;let
    ) ;define

    ;; 块级流式的输出回调：非空字符串才交给 on-chunk。
    (define (%emit-chunk! on-chunk chunk)
      (when (and on-chunk (string? chunk) (not (string-null? chunk)))
        (on-chunk chunk)
      ) ;when
    ) ;define

    ;; 排空残余输出：进程被终止后子进程可能已不再写入但管道仍未 EOF
    ;; （容器内 zombie/孙进程持有写端时常见），因此必须有界，
    ;; 否则终止分支会在此无限阻塞，调用方永远收不到结算事件。
    (define %chunk-drain-max-rounds 256)

    (define (%drain-chunks! proc on-chunk)
      (let loop
        ((remaining %chunk-drain-max-rounds))
        (if (<= remaining 0)
          #t
          (let ((chunk (process-read proc :max-bytes 65536 :stream 'stdout)))
            (if (eof-object? chunk)
              #t
              (begin
                (%emit-chunk! on-chunk chunk)
                (loop (- remaining 1))
              ) ;begin
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    ;; 先终止再排空：已产生的输出仍回调（对齐上游：aborted 命令保留已产生输出）。
    ;; wait-ms 给被强杀进程回收一个有界窗口；result 为结算值。
    (define (%terminate-chunks! proc on-chunk wait-ms result)
      (process-kill-tree proc)
      (%drain-chunks! proc on-chunk)
      (process-close proc)
      (process-wait proc wait-ms)
      result
    ) ;define

    ;; 自然结束结算：排空耗时后剩余时间可能已耗尽，进程仍存活时必须强杀进程树，
    ;; 否则返回 #f 却遗留孤儿进程。
    (define (%finish-chunks! proc on-chunk deadline-ms)
      (%drain-chunks! proc on-chunk)
      (process-close proc)
      (let ((code (process-wait proc (%calc-rem-ms deadline-ms))))
        (if code code (%kill-stream-process! proc))
      ) ;let
    ) ;define

    ;; 块级流式主循环。终止分支（超时/中止）先强杀进程树再排空已产生的输出；
    ;; 回调抛异常等非局部退出由调用方的 dynamic-wind 兜底清理。
    (define (%chunk-loop proc on-chunk deadline-ms should-abort?)
      (let loop
        ()
        (cond ((and should-abort? (should-abort?))
               (%terminate-chunks! proc on-chunk 50 'aborted)
              ) ;
              ((and deadline-ms (<= (%calc-rem-ms deadline-ms) 0))
               (%terminate-chunks! proc on-chunk 500 #f)
              ) ;
              (else
                (let ((ev (process-poll-io proc 50)))
                  (cond
                   ((eq? ev 'stdout)
                    (let ((chunk (process-read proc :max-bytes 65536 :stream 'stdout)))
                      (if (eof-object? chunk)
                        (%finish-chunks! proc on-chunk deadline-ms)
                        (begin
                          (%emit-chunk! on-chunk chunk)
                          (loop)
                        ) ;begin
                      ) ;if
                    ) ;let
                   ) ;
                   ((eq? ev 'eof) (%finish-chunks! proc on-chunk deadline-ms))
                   ((and (not (process-alive? proc)) (process-eof? proc 'stdout))
                    (%finish-chunks! proc on-chunk deadline-ms)
                   ) ;
                   (else (loop))
                  ) ;cond
                ) ;let
              ) ;else
        ) ;cond
      ) ;let
    ) ;define

    ;; 块级流式执行：与 run-streaming 的逐行回调不同，本接口在 stdout/stderr
    ;; 合并到同一管道后按原始字节块回调，保留两个流的写入顺序。
    ;; (run-streaming-chunks command :cwd cwd :on-chunk proc :timeout seconds
    ;;                       :should-abort? thunk)
    ;; 返回退出码；超时强杀时返回 #f；:should-abort? 谓词变真时杀进程树
    ;; 并返回 'aborted（对齐上游 pi 信号中止语义，已产生输出仍回调）。
    (define (run-streaming-chunks command . opts)
      (let ((cwd (%keyword-value :cwd opts #f))
            (env (%keyword-value :env opts #f))
            (on-chunk (%keyword-value :on-chunk opts #f))
            (timeout (%keyword-value :timeout opts #f))
            (should-abort? (%keyword-value :should-abort? opts #f))
           ) ;
        (when (and on-chunk (not (procedure? on-chunk)))
          (type-error "run-streaming-chunks: :on-chunk must be a procedure")
        ) ;when
        (when (and should-abort? (not (procedure? should-abort?)))
          (type-error "run-streaming-chunks: :should-abort? must be a procedure")
        ) ;when
        (when (and timeout (not (real? timeout)))
          (type-error "run-streaming-chunks: :timeout must be a real number")
        ) ;when
        (when (and timeout (<= timeout 0))
          (value-error "run-streaming-chunks: :timeout must be a positive number")
        ) ;when
        (let* ((proc (process-spawn command
                       :cwd    cwd
                       :env    env
                       :stdin  'null
                       :stdout 'pipe
                       :stderr 'stdout
                     ) ;process-spawn
               ) ;proc
               (deadline-ms (and timeout (+ (%current-time-ms) (* timeout 1000.0))))
              ) ;
          ;; on-chunk / should-abort? 抛异常时子进程仍在运行、管道永不关闭：
          ;; 循环必须由 dynamic-wind 保护，清理分支统一强杀进程树并关闭管道
          ;; （清理分支不再回调 on-chunk，避免异常展开期间二次抛错）。
          (dynamic-wind (lambda () #f)
            (lambda () (%chunk-loop proc on-chunk deadline-ms should-abort?))
            (lambda () (%cleanup-stream-process! proc))
          ) ;dynamic-wind
        ) ;let*
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
