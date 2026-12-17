;; virtual-memory-info?
;; 判断对象是否为 virtual-memory-info 记录。
;;
;; 语法
;; ----
;; (virtual-memory-info? x)
;;
;; 参数
;; ----
;; x : any
;; 待检测的对象。
;;
;; 返回值
;; ----
;; boolean
;; x 是 virtual-memory-info 记录时返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; virtual-memory-info 记录由 virtual-memory 创建，
;; 其字段通过 virtual-memory-info-total、virtual-memory-info-available
;; 等访问器读取。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (virtual-memory-info? (virtual-memory)))
(check-false (virtual-memory-info? '()))
(check-false (virtual-memory-info? #f))
(check-false (virtual-memory-info? 42))
(check-false (virtual-memory-info? '(a b c)))

(check-report)
