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
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;

(define-library (liii psutil process)
  ;; 进程资源信息
  (export process-memory-info process-num-threads process-cpu-times
    process-cpu-percent process-children process-info
  ) ;export
  ;; 进程身份与生命周期（只读观测）
  (export pid-exists? process-name process-exe process-ppid process-create-time
    process-status
  ) ;export
  (export process-cmdline)
  ;; process-info 聚合记录（与查询函数同居本库）
  (export process-info? process-info-pid process-info-name process-info-exe
    process-info-ppid process-info-create-time process-info-status
    process-info-cpu-times process-info-memory-info process-info-num-threads
  ) ;export
  (import (scheme base)
    (scheme cxr)
    (scheme time)
    (liii base)
    (liii error)
    (liii list)
    (liii os)
    (liii psutil cpu-times)
    (liii psutil memory-info)
    (liii time)
  ) ;import
  (begin

    ;; 将 C++ glue 返回的 (rss vms shared pss private) 转换为 memory-info 构造器
    ;; 所需的字段顺序 (rss vms pss shared private)：shared 与 pss 在两处
    ;; 接口中位置相反，具名形参可避免后续再次错位。
    (define (%memory-info-from-raw rss vms shared pss private)
      (memory-info rss vms pss shared private)
    ) ;define

    (define* (process-memory-info (pid (getpid)))
      (apply %memory-info-from-raw (g_process-memory-info pid))
    ) ;define*

    (define* (process-num-threads (pid (getpid))) (g_process-num-threads pid))

    ;; pid 存在性探测：整数 pid 永不抛错，非正整数一律返回 #f。
    (define* (pid-exists? (pid (getpid))) (g_pid-exists? pid))

    (define* (process-name (pid (getpid))) (g_process-name pid))

    (define* (process-exe (pid (getpid))) (g_process-exe pid))

    (define* (process-cmdline (pid (getpid))) (g_process-cmdline pid))

    (define* (process-ppid (pid (getpid))) (g_process-ppid pid))

    (define* (process-create-time (pid (getpid))) (g_process-create-time pid))

    (define* (process-status (pid (getpid))) (g_process-status pid))

    (define* (process-cpu-times (pid (getpid)))
      (let ((times (g_process-cpu-times pid)))
        (cpu-times (car times) (cadr times) (caddr times) (cadddr times))
      ) ;let
    ) ;define*

    ;; 直接子进程 pid 列表（不含孙进程），无子进程时返回空表。
    (define* (process-children (pid (getpid))) (g_process-children pid))

    ;; 两次采样之间的 CPU 占用百分比（单核为 100，可超过 100）。
    ;; 首次调用立即返回 0.0（无历史采样点），与 psutil 语义一致；
    ;; interval 省略时非阻塞（立即再采一次），传入正数时先 sleep 再采样。
    (define %cpu-last-samples '())

    (define (%cpu-sample-total times)
      (+ (cpu-times-user times)
        (cpu-times-system times)
        (cpu-times-children-user times)
        (cpu-times-children-system times)
      ) ;+
    ) ;define

    (define* (process-cpu-percent (pid (getpid)) (interval #f))
      (unless (and (integer? pid) (exact? pid))
        (type-error "process-cpu-percent: pid must be an exact integer" pid)
      ) ;unless
      (when (<= pid 0)
        (value-error (string-append "process-cpu-percent failed for process " (number->string pid))
        ) ;value-error
      ) ;when
      (unless (or (not interval) (and (real? interval) (>= interval 0)))
        (type-error "process-cpu-percent: interval must be a non-negative real or #f"
          interval
        ) ;type-error
      ) ;unless
      (let ((start (%cpu-sample-total (process-cpu-times pid))) (t0 (current-second)))
        (when (and interval (> interval 0))
          (sleep interval)
        ) ;when
        (let* ((end (%cpu-sample-total (process-cpu-times pid)))
               (t1 (current-second))
               (prev (assoc pid %cpu-last-samples))
              ) ;
          (set! %cpu-last-samples
            (cons (cons pid (cons end t1))
              (filter
                (lambda (entry) (not (= (car entry) pid)))
                %cpu-last-samples
              ) ;filter
            ) ;cons
          ) ;set!
          (if (not prev)
            0.0
            (let ((elapsed (- t1 (cddr prev))) (delta (- end (cadr prev))))
              (if (<= elapsed 0) 0.0 (* 100.0 (/ (max 0.0 delta) elapsed)))
            ) ;let
          ) ;if
        ) ;let*
      ) ;let
    ) ;define*

    ;; 采集时进程恰好退出/被回收的字段回退 #f；进程整体不存在时仍报错。
    (define (%snapshot thunk)
      (catch 'process-not-found-error thunk (lambda args #f))
    ) ;define

    ;; 进程信息聚合快照：逐字段采集，不保证各字段来自同一时刻。
    ;; 构造器使用内部名 %make-process-info：s7 对“同名先 define* 后重绑定”
    ;; 的调用点会内联旧函数体，公开同名构造器会破坏查询语义，
    ;; 故聚合 record 的公开构造器不对外提供（由本函数负责构造）。
    (define* (process-info (pid (getpid)))
      (unless (and (integer? pid) (exact? pid))
        (type-error "process-info: pid must be an exact integer" pid)
      ) ;unless
      (when (<= pid 0)
        (value-error (string-append "process-info failed for process " (number->string pid))
        ) ;value-error
      ) ;when
      ;; 先以 name 探测进程存在性/权限：不存在时直接报错，
      ;; 避免全字段被 %snapshot 吞掉后返回空记录。
      (process-name pid)
      (%make-process-info pid
        (%snapshot (lambda () (process-name pid)))
        (%snapshot (lambda () (process-exe pid)))
        (%snapshot (lambda () (process-ppid pid)))
        (%snapshot (lambda () (process-create-time pid)))
        (%snapshot (lambda () (process-status pid)))
        (%snapshot (lambda () (process-cpu-times pid)))
        (%snapshot (lambda () (process-memory-info pid)))
        (%snapshot (lambda () (process-num-threads pid)))
      ) ;%make-process-info
    ) ;define*

    ;; 聚合 record：字段均为必选（无默认值），由 process-info 按位置构造；
    ;; 平台不可得或采集时进程已退出的字段为 #f。
    (define-record-type <process-info>
      (%make-process-info pid name exe ppid create-time status cpu-times
        memory-info num-threads
      ) ;%make-process-info
      process-info?
      (pid process-info-pid)
      (name process-info-name)
      (exe process-info-exe)
      (ppid process-info-ppid)
      (create-time process-info-create-time)
      (status process-info-status)
      (cpu-times process-info-cpu-times)
      (memory-info process-info-memory-info)
      (num-threads process-info-num-threads)
    ) ;define-record-type

  ) ;begin
) ;define-library
