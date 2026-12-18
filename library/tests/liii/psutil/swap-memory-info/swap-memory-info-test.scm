;; swap-memory-info
;; 创建系统交换分区信息记录。
;;
;; 语法
;; ----
;; (swap-memory-info total used free [percent] [sin] [sout])
;;
;; 参数
;; ----
;; total : exact-integer?
;;   交换分区总字节数。
;; used : exact-integer?
;;   已用交换分区字节数。
;; free : exact-integer?
;;   空闲交换分区字节数。
;; percent : real? 或 #f（默认 #f）
;;   占用百分比（0–100）。
;; sin : exact-integer? 或 #f（默认 #f）
;;   自启动以来累计换入字节数，Windows 上为 0。
;; sout : exact-integer? 或 #f（默认 #f）
;;   自启动以来累计换出字节数，Windows 上为 0。
;;
;; 返回值
;; ----
;; swap-memory-info?
;;   新创建的交换分区信息记录，各字段通过 swap-memory-info-* 访问器读取。
;;
;; 说明
;; ----
;; swap-memory 内部使用本构造器创建记录；
;; 直接构造主要用于测试与序列化场景。

(import (liii check) (liii psutil swap-memory-info))

(check-set-mode! 'report-failed)

;; 1. 六字段构造

(define info (swap-memory-info 2048 1024 1024 50.0 4096 8192))
(check-true (swap-memory-info? info))
(check (swap-memory-info-total info) => 2048)
(check (swap-memory-info-used info) => 1024)
(check (swap-memory-info-free info) => 1024)
(check (swap-memory-info-percent info) => 50.0)
(check (swap-memory-info-sin info) => 4096)
(check (swap-memory-info-sout info) => 8192)

;; 2. 省略后三字段时默认 #f

(define info2 (swap-memory-info 4096 2048 2048))
(check-true (swap-memory-info? info2))
(check (swap-memory-info-percent info2) => #f)
(check (swap-memory-info-sin info2) => #f)
(check (swap-memory-info-sout info2) => #f)

;; 3. 关键字构造

(define info3 (swap-memory-info :total 1 :used 2 :free 3))
(check (swap-memory-info-total info3) => 1)
(check (swap-memory-info-used info3) => 2)
(check (swap-memory-info-free info3) => 3)

(check-report)
