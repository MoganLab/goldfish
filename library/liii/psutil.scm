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

(define-library (liii psutil)
  ;; 进程身份与生命周期（只读观测）
  (export pid-exists? process-name process-exe process-ppid process-create-time
    process-status
  ) ;export
  (export process-cmdline)
  ;; 进程资源信息
  (export process-memory-info process-num-threads process-cpu-times
    process-cpu-percent process-children process-info
  ) ;export
  ;; memory-info 记录
  (export memory-info memory-info? memory-info-resident-set-memory-size
    memory-info-virtual-memory-size memory-info-proportional-set-memory-size
    memory-info-shared-memory-size memory-info-private-memory-size
  ) ;export
  ;; cpu-times 记录
  (export cpu-times cpu-times? cpu-times-user cpu-times-system
    cpu-times-children-user cpu-times-children-system
  ) ;export
  ;; process-info 聚合记录（record 与查询函数同居 (liii psutil process)）
  (export process-info? process-info-pid process-info-name process-info-exe
    process-info-ppid process-info-create-time process-info-status
    process-info-cpu-times process-info-memory-info process-info-num-threads
  ) ;export
  ;; 系统信息
  (export boot-time)
  (export cpu-count) ;export
  (export cpu-percent) ;export
  (import (scheme base)
    (liii error)
    (liii time)
    (liii psutil cpu-times)
    (liii psutil memory-info)
    (liii psutil process)
  ) ;import
  (begin

    (define (boot-time)
      (g_boot-time)
    ) ;define

    (define (cpu-count)
      (g_cpu-count)
    ) ;define

    ;; 系统级 CPU 占用百分比（与 Python psutil.cpu_percent() 语义一致）。
    ;; interval 为 #f/0 时非阻塞（基于上次采样的瞬时值）；
    ;; interval 为正数时先 sleep 再采样，返回该时段占用率；
    ;; 首次调用返回 0.0（无历史采样点）。
    (define %last-system-cpu-sample #f)

    (define (cpu-percent . args)
      (let ((interval (if (null? args) #f (car args))))
        (unless (or (not interval) (and (real? interval) (>= interval 0)))
          (type-error "cpu-percent: interval must be a non-negative real or #f" interval)
        ) ;unless
        (let ((sample (g_system-cpu-times)))
          (let ((total (car sample)) (idle (cadr sample)))
            (when (and interval (> interval 0))
              (sleep interval)
              (let ((again (g_system-cpu-times)))
                (set! total (car again))
                (set! idle (cadr again))
              ) ;let
            ) ;when
            (let ((prev %last-system-cpu-sample))
              (set! %last-system-cpu-sample (cons total idle))
              (if (not prev)
                0.0
                (let ((total-delta (- total (car prev)))
                       (idle-delta (- idle (cdr prev)))
                      ) ;
                  (if (<= total-delta 0)
                    0.0
                    (let ((busy-delta (- total-delta idle-delta)))
                      (* 100.0 (/ (max 0.0 busy-delta) total-delta))
                    ) ;let
                  ) ;if
                ) ;let
              ) ;if
            ) ;let
          ) ;let
        ) ;let
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
