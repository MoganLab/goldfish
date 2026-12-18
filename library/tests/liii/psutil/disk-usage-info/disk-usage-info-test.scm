;; disk-usage-info
;; 创建磁盘使用信息记录。
;;
;; 语法
;; ----
;; (disk-usage-info total used free [percent])
;;
;; 参数
;; ----
;; total : exact-integer?
;;   磁盘总字节数。
;; used : exact-integer?
;;   已用磁盘字节数。
;; free : exact-integer?
;;   空闲磁盘字节数。
;; percent : real? 或 #f（默认 #f）
;;   占用百分比（0–100）。
;;
;; 返回值
;; ----
;; disk-usage-info?
;;   新创建的磁盘使用信息记录，各字段通过 disk-usage-info-* 访问器读取。
;;
;; 说明
;; ----
;; disk-usage 内部使用本构造器创建记录；
;; 直接构造主要用于测试与序列化场景。

(import (liii check) (liii psutil disk-usage-info))

(check-set-mode! 'report-failed)

;; 1. 四字段构造

(define info (disk-usage-info 1024 256 768 25.0))
(check-true (disk-usage-info? info))
(check (disk-usage-info-total info) => 1024)
(check (disk-usage-info-used info) => 256)
(check (disk-usage-info-free info) => 768)
(check (disk-usage-info-percent info) => 25.0)

;; 2. 省略 percent 时默认 #f

(define info2 (disk-usage-info 4096 1024 3072))
(check-true (disk-usage-info? info2))
(check (disk-usage-info-percent info2) => #f)

;; 3. 关键字构造

(define info3 (disk-usage-info :total 1 :used 2 :free 3))
(check (disk-usage-info-total info3) => 1)
(check (disk-usage-info-used info3) => 2)
(check (disk-usage-info-free info3) => 3)
(check (disk-usage-info-percent info3) => #f)

(check-report)
