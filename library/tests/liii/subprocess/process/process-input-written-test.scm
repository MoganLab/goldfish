;; process-input-written
;; 返回由独立写线程异步写入子进程 stdin 的字节数。
;;
;; 语法
;; ----
;; (process-input-written proc)
;;
;; 参数
;; ----
;; proc : process
;; 进程对象。
;;
;; 返回值
;; ----
;; integer
;; 已写入该进程 stdin 的字节数。配合 process-spawn 的 :input 使用：
;; :input 由独立写线程异步写入并关闭写端，本函数读取该线程累计写入字节数。
;;
;; 错误处理
;; ----
;; 入参非 process 时抛 type-error。
;;
;; 注意
;; ----
;; :input 较大且子进程把 stdin 转发到 :stdout 'pipe 时，须由调用方并发排空
;; stdout，否则 stdin/stdout 互相等待会死锁（这是 process-spawn 的固有语义，
;; run-pipe 会自动排空各级输出）。本测试用小输入并在等待前排空 stdout。

(import (liii check) (liii subprocess))

(check-set-mode! 'report-failed)

;; process-read 只读当前缓冲区可用数据，并发调度下可能分多次返回；
;; 本辅助循环读 stdout 直到 EOF，累加后量取长度，避免读取不完整。

(define (read-all-stdout proc)
  (let loop
    ((acc ""))
    (let ((chunk (process-read proc :stream 'stdout)))
      (if (eof-object? chunk) acc (loop (string-append acc chunk)))
    ) ;let
  ) ;let
) ;define

;; 小输入：写线程写完即关闭写端（EOF），先排空 stdout 再 wait，cat 收 EOF 退出。
(let ((proc (process-spawn '(cat) :stdout 'pipe :input "hello")))
  (check (string-length (read-all-stdout proc)) => 5)
  (check (process-input-written proc) => 5)
  (check (process-wait proc 5000) => 0)
  (process-close proc)
) ;let

;; 空输入：写线程立即写完并关闭，已写入字节数为 0，cat 收 EOF 退出。
(let ((proc (process-spawn '(cat) :stdout 'pipe :input "")))
  (check (eof-object? (process-read proc :stream 'stdout)) => #t)
  (check (process-input-written proc) => 0)
  (check (process-wait proc 5000) => 0)
  (process-close proc)
) ;let

;; 接近管道缓冲区上限（8KB < 64KB）仍可一次写完不阻塞调用方。
(let ((proc (process-spawn '(cat) :stdout 'pipe :input (make-string 8192 #\x))))
  (check (string-length (read-all-stdout proc)) => 8192)
  (check (process-input-written proc) => 8192)
  (check (process-wait proc 5000) => 0)
  (process-close proc)
) ;let

;; 错误处理：非 process 入参抛 type-error。
(check-catch 'type-error (process-input-written 42))
(check-catch 'type-error (process-input-written "invalid"))
(check-catch 'type-error (process-input-written #f))

(check-report)
