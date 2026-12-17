;; memory-info
;; 创建进程内存信息记录。
;;
;; 语法
;; ----
;; (memory-info resident-set-memory-size virtual-memory-size
;;   [proportional-set-memory-size] [shared-memory-size] [private-memory-size])
;;
;; 参数
;; ----
;; resident-set-memory-size : exact-integer?
;;   驻留物理内存字节数。
;; virtual-memory-size : exact-integer?
;;   虚拟内存字节数。
;; proportional-set-memory-size : exact-integer? 或 #f（默认 #f）
;;   按比例分摊的物理内存字节数，平台不可得时为 #f。
;; shared-memory-size : exact-integer? 或 #f（默认 #f）
;;   共享内存字节数，仅 Linux 可得。
;; private-memory-size : exact-integer? 或 #f（默认 #f）
;;   私有内存字节数，Linux/Windows 可得。
;;
;; 返回值
;; ----
;; memory-info?
;;   新创建的内存信息记录，各字段通过 memory-info-* 访问器读取。
;;
;; 说明
;; ----
;; process-memory-info 内部使用本构造器创建记录；
;; 直接构造主要用于测试与序列化场景。

(import (liii check) (liii psutil memory-info))

(check-set-mode! 'report-failed)

;; 1. 三字段构造

(define info (memory-info 1024 2048 512))
(check-true (memory-info? info))
(check (memory-info-resident-set-memory-size info) => 1024)
(check (memory-info-virtual-memory-size info) => 2048)
(check (memory-info-proportional-set-memory-size info) => 512)

;; 2. 省略第三字段时默认 #f

(define info2 (memory-info 4096 8192))
(check-true (memory-info? info2))
(check (memory-info-proportional-set-memory-size info2) => #f)

;; 3. 关键字构造

(define info3 (memory-info :resident-set-memory-size 1 :virtual-memory-size 2))
(check (memory-info-resident-set-memory-size info3) => 1)
(check (memory-info-virtual-memory-size info3) => 2)
(check (memory-info-proportional-set-memory-size info3) => #f)

;; 4. 五字段构造与新增字段默认值

(define info4 (memory-info 10 20 30 40 50))
(check (memory-info-shared-memory-size info4) => 40)
(check (memory-info-private-memory-size info4) => 50)
(check (memory-info-shared-memory-size info2) => #f)
(check (memory-info-private-memory-size info2) => #f)

(check-report)
