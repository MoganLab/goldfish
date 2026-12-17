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
  (export process-memory-info process-num-threads)
  ;; 进程身份与生命周期（只读观测）
  (export pid-exists? process-name process-exe process-ppid process-create-time
    process-status
  ) ;export
  (import (scheme base) (liii base) (liii os) (liii psutil memory-info))
  (begin

    (define* (process-memory-info (pid (getpid)))
      (let ((info (g_process-memory-info pid)))
        (memory-info (car info) (cadr info) (caddr info))
      ) ;let
    ) ;define*

    (define* (process-num-threads (pid (getpid))) (g_process-num-threads pid))

    ;; pid 存在性探测：整数 pid 永不抛错，非正整数一律返回 #f。
    (define* (pid-exists? (pid (getpid))) (g_pid-exists? pid))

    (define* (process-name (pid (getpid))) (g_process-name pid))

    (define* (process-exe (pid (getpid))) (g_process-exe pid))

    (define* (process-ppid (pid (getpid))) (g_process-ppid pid))

    (define* (process-create-time (pid (getpid))) (g_process-create-time pid))

    (define* (process-status (pid (getpid))) (g_process-status pid))

  ) ;begin
) ;define-library
