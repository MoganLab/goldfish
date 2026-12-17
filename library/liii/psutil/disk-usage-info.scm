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

(define-library (liii psutil disk-usage-info)
  (export disk-usage-info disk-usage-info?
    disk-usage-info-total disk-usage-info-used
    disk-usage-info-free disk-usage-info-percent
  ) ;export
  (import (scheme base) (liii base))
  (begin

    ;; 磁盘使用信息记录，total/used/free 单位为字节（exact integer），
    ;; percent 为占用百分比（inexact real，0–100）：used / total * 100。
    ;; 与 Python psutil.disk_usage() 的核心字段对齐。
    (define*-record-type <disk-usage-info>
      (disk-usage-info total used free (percent #f))
      disk-usage-info?
      (total disk-usage-info-total)
      (used disk-usage-info-used)
      (free disk-usage-info-free)
      (percent disk-usage-info-percent)
    ) ;define*-record-type

  ) ;begin
) ;define-library
