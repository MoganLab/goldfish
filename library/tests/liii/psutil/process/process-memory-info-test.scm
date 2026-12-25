;; process-memory-info
;; 查询当前或指定进程的内存信息，返回 memory-info record。
;;
;; 语法
;; ----
;; (process-memory-info)
;; (process-memory-info pid)
;;
;; 参数
;; ----
;; pid : 正精确整数
;; 要查询的进程号，省略时查询当前进程。
;;
;; 返回值
;; ----
;; memory-info?
;; 包含驻留物理内存、虚拟内存与按比例分摊内存的记录对象，
;; 各字段通过 memory-info-* 访问器读取：
;;   - resident-set-memory-size：驻留物理内存字节数
;;   - virtual-memory-size：虚拟内存字节数
;;   - proportional-set-memory-size：按比例分摊的物理内存字节数（仅 Linux 可得）
;;   - shared-memory-size：共享内存字节数（仅 Linux 可得）
;;   - private-memory-size：私有内存字节数（Linux/Windows 可得）
;;
;; 说明
;; ----
;; 底层 g_process-memory-info 按 (rss vms shared pss private) 返回，
;; 本函数内部将其转换为 memory-info 构造器所需的 (rss vms pss shared private)，
;; 以具名形参避免 shared 与 pss 在两处接口中位置相反导致的错位。
;;
;; 错误处理
;; ----
;; type-error
;; PID 不是精确整数时抛出。
;;
;; value-error
;; PID 不是正整数时抛出。
;;
;; process-not-found-error
;; 进程不存在时抛出。

(import (liii check) (liii os) (liii psutil))

(check-set-mode! 'report-failed)

;; 字段映射回归：底层 g_process-memory-info 返回 (rss vms shared pss private)，
;; process-memory-info 内部转换为 (rss vms pss shared private)。
;; 通过 funclet 取出私有转换函数 %memory-info-from-raw，用固定输入覆盖五种
;; 平台场景，确保 shared 与 pss 不再相互错位。

(define %memory-info-from-raw
  (let-ref (funclet process-memory-info) '%memory-info-from-raw)
) ;define

(define (raw->info raw)
  (apply %memory-info-from-raw raw)
) ;define

;; Linux 完整数据：shared=30, pss=40 应分别落到 shared、pss 字段
(let ((info (raw->info '(100 200 30 40 50))))
  (check (memory-info-resident-set-memory-size info) => 100)
  (check (memory-info-virtual-memory-size info) => 200)
  (check (memory-info-proportional-set-memory-size info) => 40)
  (check (memory-info-shared-memory-size info) => 30)
  (check (memory-info-private-memory-size info) => 50)
) ;let

;; Linux smaps_rollup 不可得：pss 与 private 为 #f，shared 仍保留
(let ((info (raw->info '(100 200 30 #f #f))))
  (check (memory-info-proportional-set-memory-size info) => #f)
  (check (memory-info-shared-memory-size info) => 30)
  (check (memory-info-private-memory-size info) => #f)
) ;let

;; Windows：shared 与 pss 不可得，private 可得
(let ((info (raw->info '(100 200 #f #f 50))))
  (check (memory-info-proportional-set-memory-size info) => #f)
  (check (memory-info-shared-memory-size info) => #f)
  (check (memory-info-private-memory-size info) => 50)
) ;let

;; macOS：shared、pss、private 均不可得
(let ((info (raw->info '(100 200 #f #f #f))))
  (check (memory-info-proportional-set-memory-size info) => #f)
  (check (memory-info-shared-memory-size info) => #f)
  (check (memory-info-private-memory-size info) => #f)
) ;let

;; 零值字段：合法的 0 不应被当作缺失
(let ((info (raw->info '(100 200 0 40 0))))
  (check (memory-info-proportional-set-memory-size info) => 40)
  (check (memory-info-shared-memory-size info) => 0)
  (check (memory-info-private-memory-size info) => 0)
) ;let

(define info (process-memory-info))
(check-true (memory-info? info))

(let ((explicit-info (process-memory-info (getpid))))
  (check-true (memory-info? explicit-info))
  (check-true (> (memory-info-resident-set-memory-size explicit-info) 0))
  (check-true (> (memory-info-virtual-memory-size explicit-info) 0))
  ;; 新增字段：平台不可得时为 #f，可得时为非负整数
  (for-each
    (lambda (value)
      (check-true (or (not value) (and (integer? value) (>= value 0))))
    ) ;lambda
    (list (memory-info-shared-memory-size explicit-info)
      (memory-info-private-memory-size explicit-info)
      (memory-info-proportional-set-memory-size explicit-info)
    ) ;list
  ) ;for-each
) ;let

(for-each (lambda (pid) (check-catch 'type-error (process-memory-info pid)))
  (list "1" 1.0 #t #f 'pid)
) ;for-each
(check-catch 'value-error (process-memory-info 0))
(check-catch 'value-error (process-memory-info -1))
(check-catch 'process-not-found-error (process-memory-info 999999))

(check-report)
