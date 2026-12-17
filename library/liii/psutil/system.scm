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

(define-library (liii psutil system)
  ;; 系统信息
  (export boot-time cpu-count cpu-percent virtual-memory swap-memory)
  (export disk-usage) ;export
  (import (scheme base)
    (scheme cxr)
    (liii base)
    (liii error)
    (liii time)
    (liii psutil disk-usage-info)
    (liii psutil virtual-memory-info)
    (liii psutil swap-memory-info)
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

    ;; 系统物理内存信息，返回 virtual-memory-info 记录。
    ;; percent = (total - available) / total * 100，与 psutil 一致。
    (define (virtual-memory)
      (let ((info (g_virtual-memory)))
        (let ((total (car info))
               (available (cadr info))
               (used (caddr info))
               (free (cadddr info))
              ) ;
          (let ((percent (if (> total 0) (* 100.0 (/ (- total available) total)) 0.0)))
            (virtual-memory-info total available used free percent)
          ) ;let
        ) ;let
      ) ;let
    ) ;define

    ;; 系统交换分区信息，返回 swap-memory-info 记录。
    ;; percent = used / total * 100，与 psutil 一致。
    (define (swap-memory)
      (let ((info (g_swap-memory)))
        (let ((total (car info))
               (used (cadr info))
               (free (caddr info))
               (sin (list-ref info 3))
               (sout (list-ref info 4))
              ) ;
          (let ((percent (if (> total 0) (* 100.0 (/ used total)) 0.0)))
            (swap-memory-info total used free percent sin sout)
          ) ;let
        ) ;let
      ) ;let
    ) ;define

    ;; 磁盘使用信息，返回 disk-usage-info 记录。
    ;; percent = used / total * 100，与 psutil 一致。
    ;; path 为路径字符串（驱动器根或任意目录）。
    (define (disk-usage path)
      (unless (string? path)
        (type-error "disk-usage: path must be a string" path)
      ) ;unless
      (let ((info (g_disk-usage path)))
        (let ((total (car info))
               (used (cadr info))
               (free (caddr info))
              ) ;
          (let ((percent (if (> total 0) (* 100.0 (/ used total)) 0.0)))
            (disk-usage-info total used free percent)
          ) ;let
        ) ;let
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
