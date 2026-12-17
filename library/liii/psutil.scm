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
  ;; 进程内存与线程
  (export process-memory-info process-num-threads)
  ;; 进程身份与生命周期（只读观测）
  (export pid-exists? process-name process-exe process-ppid process-create-time
    process-status
  ) ;export
  ;; memory-info 记录
  (export memory-info? memory-info-resident-set-memory-size
    memory-info-virtual-memory-size memory-info-proportional-set-memory-size
  ) ;export
  ;; 系统信息
  (export boot-time)
  (import (scheme base) (liii psutil memory-info) (liii psutil process))
  (begin

    (define (boot-time)
      (g_boot-time)
    ) ;define

  ) ;begin
) ;define-library
