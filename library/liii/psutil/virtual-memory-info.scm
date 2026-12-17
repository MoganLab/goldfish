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

(define-library (liii psutil virtual-memory-info)
  (export virtual-memory-info virtual-memory-info?
    virtual-memory-info-total virtual-memory-info-available
    virtual-memory-info-used virtual-memory-info-free
    virtual-memory-info-percent
  ) ;export
  (import (scheme base) (liii base))
  (begin

    ;; 系统物理内存信息记录，total/available/used/free 单位为字节（exact integer），
    ;; percent 为占用百分比（inexact real，0–100）：(total - available) / total * 100。
    ;; 与 Python psutil.virtual_memory() 的核心字段对齐。
    (define*-record-type <virtual-memory-info>
      (virtual-memory-info total available used free (percent #f))
      virtual-memory-info?
      (total virtual-memory-info-total)
      (available virtual-memory-info-available)
      (used virtual-memory-info-used)
      (free virtual-memory-info-free)
      (percent virtual-memory-info-percent)
    ) ;define*-record-type

  ) ;begin
) ;define-library
