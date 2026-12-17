;; process-info?
;; 判断对象是否为 process-info 聚合记录。
;;
;; 语法
;; ----
;; (process-info? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意对象。
;;
;; 返回值
;; ----
;; boolean?
;; obj 是 process-info 记录时返回 #t，否则返回 #f。

(import (liii check) (liii psutil))

(check-set-mode! 'report-failed)

(check-true (process-info? (process-info)))
(check-false (process-info? '((pid . 1))))
(check-false (process-info? 1))
(check-false (process-info? #f))
(check-false (process-info? (process-memory-info)))

(check-report)
