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

(define-library (liii psutil memory-info)
  (export memory-info memory-info?
    memory-info-resident-set-memory-size memory-info-virtual-memory-size
    memory-info-proportional-set-memory-size
    memory-info-shared-memory-size memory-info-private-memory-size
  ) ;export
  (import (scheme base) (liii base))
  (begin

    ;; 进程内存信息记录，各字段单位为字节；平台不可得的字段为 #f：
    ;; proportional-set-memory-size 仅 Linux 可得；
    ;; shared-memory-size 仅 Linux 可得；private-memory-size 仅 Linux/Windows 可得。
    (define*-record-type <memory-info>
      (memory-info resident-set-memory-size
        virtual-memory-size
        (proportional-set-memory-size #f)
        (shared-memory-size #f)
        (private-memory-size #f)
      ) ;memory-info
      memory-info?
      (resident-set-memory-size memory-info-resident-set-memory-size)
      (virtual-memory-size memory-info-virtual-memory-size)
      (proportional-set-memory-size memory-info-proportional-set-memory-size)
      (shared-memory-size memory-info-shared-memory-size)
      (private-memory-size memory-info-private-memory-size)
    ) ;define*-record-type

  ) ;begin
) ;define-library
