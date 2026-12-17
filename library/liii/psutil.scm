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
  ;; virtual-memory-info 记录
  (export virtual-memory-info virtual-memory-info?
    virtual-memory-info-total virtual-memory-info-available
    virtual-memory-info-used virtual-memory-info-free virtual-memory-info-percent
  ) ;export
  ;; swap-memory-info 记录
  (export swap-memory-info swap-memory-info?
    swap-memory-info-total swap-memory-info-used swap-memory-info-free
    swap-memory-info-percent swap-memory-info-sin swap-memory-info-sout
  ) ;export
  ;; disk-usage-info 记录
  (export disk-usage-info disk-usage-info? disk-usage-info-total
    disk-usage-info-used disk-usage-info-free disk-usage-info-percent
  ) ;export
  ;; 系统信息
  (export boot-time cpu-count cpu-percent virtual-memory swap-memory disk-usage)
  (import (scheme base)
    (liii psutil cpu-times)
    (liii psutil disk-usage-info)
    (liii psutil memory-info)
    (liii psutil process)
    (liii psutil swap-memory-info)
    (liii psutil system)
    (liii psutil virtual-memory-info)
  ) ;import
) ;define-library
