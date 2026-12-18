;; disk-usage-info?
;; 判断对象是否为 disk-usage-info 记录。
;;
;; 语法
;; ----
;; (disk-usage-info? x)
;;
;; 参数
;; ----
;; x : any
;; 待检测的对象。
;;
;; 返回值
;; ----
;; boolean
;; x 是 disk-usage-info 记录时返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; disk-usage-info 记录由 disk-usage 创建，
;; 其字段通过 disk-usage-info-total、disk-usage-info-used 等访问器读取。

(import (liii check) (liii psutil) (scheme process-context))

(check-set-mode! 'report-failed)

(check-true
  (disk-usage-info? (disk-usage (car (command-line))))
) ;check-true
(check-false (disk-usage-info? '()))
(check-false (disk-usage-info? #f))
(check-false (disk-usage-info? 42))
(check-false (disk-usage-info? '(a b c)))

(check-report)
