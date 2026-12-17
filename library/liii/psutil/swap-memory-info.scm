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

(define-library (liii psutil swap-memory-info)
  (export swap-memory-info swap-memory-info?
    swap-memory-info-total swap-memory-info-used swap-memory-info-free
    swap-memory-info-percent swap-memory-info-sin swap-memory-info-sout
  ) ;export
  (import (scheme base) (liii base))
  (begin

    ;; 系统交换分区信息记录，total/used/free/sin/sout 单位为字节（exact integer），
    ;; percent 为占用百分比（inexact real，0–100）：used / total * 100。
    ;; sin/sout 为自启动以来累计换入/换出字节数，Windows 上恒为 0。
    ;; 与 Python psutil.swap_memory() 的核心字段对齐。
    (define*-record-type <swap-memory-info>
      (swap-memory-info total used free (percent #f) (sin #f) (sout #f))
      swap-memory-info?
      (total swap-memory-info-total)
      (used swap-memory-info-used)
      (free swap-memory-info-free)
      (percent swap-memory-info-percent)
      (sin swap-memory-info-sin)
      (sout swap-memory-info-sout)
    ) ;define*-record-type

  ) ;begin
) ;define-library
