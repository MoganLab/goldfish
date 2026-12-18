;; virtual-memory-info
;; 创建系统物理内存信息记录。
;;
;; 语法
;; ----
;; (virtual-memory-info total available used free [percent])
;;
;; 参数
;; ----
;; total : exact-integer?
;;   物理内存总字节数。
;; available : exact-integer?
;;   可用物理内存字节数。
;; used : exact-integer?
;;   已用物理内存字节数。
;; free : exact-integer?
;;   空闲物理内存字节数。
;; percent : real? 或 #f（默认 #f）
;;   占用百分比（0–100）。
;;
;; 返回值
;; ----
;; virtual-memory-info?
;;   新创建的物理内存信息记录，各字段通过 virtual-memory-info-* 访问器读取。
;;
;; 说明
;; ----
;; virtual-memory 内部使用本构造器创建记录；
;; 直接构造主要用于测试与序列化场景。

(import (liii check) (liii psutil virtual-memory-info))

(check-set-mode! 'report-failed)

;; 1. 五字段构造

(define info (virtual-memory-info 1024 256 512 256 25.0))
(check-true (virtual-memory-info? info))
(check (virtual-memory-info-total info) => 1024)
(check (virtual-memory-info-available info) => 256)
(check (virtual-memory-info-used info) => 512)
(check (virtual-memory-info-free info) => 256)
(check (virtual-memory-info-percent info) => 25.0)

;; 2. 省略 percent 时默认 #f

(define info2 (virtual-memory-info 4096 1024 2048 1024))
(check-true (virtual-memory-info? info2))
(check (virtual-memory-info-percent info2) => #f)

;; 3. 关键字构造

(define info3 (virtual-memory-info :total 1 :available 2 :used 3 :free 4))
(check (virtual-memory-info-total info3) => 1)
(check (virtual-memory-info-available info3) => 2)
(check (virtual-memory-info-used info3) => 3)
(check (virtual-memory-info-free info3) => 4)
(check (virtual-memory-info-percent info3) => #f)

(check-report)
