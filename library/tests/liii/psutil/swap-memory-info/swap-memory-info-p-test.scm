;; swap-memory-info?
;; 判断对象是否为 swap-memory-info 记录。
;;
;; 语法
;; ----
;; (swap-memory-info? x)
;;
;; 参数
;; ----
;; x : any
;; 待检测的对象。
;;
;; 返回值
;; ----
;; boolean
;; x 是 swap-memory-info 记录时返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; swap-memory-info 记录由 swap-memory 创建，
;; 其字段通过 swap-memory-info-total、swap-memory-info-used
;; 等访问器读取。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (swap-memory-info? (swap-memory)))
(check-false (swap-memory-info? '()))
(check-false (swap-memory-info? #f))
(check-false (swap-memory-info? 42))
(check-false (swap-memory-info? '(a b c)))

(check-report)
