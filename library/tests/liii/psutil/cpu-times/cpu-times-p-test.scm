;; cpu-times?
;; 判断对象是否为 cpu-times 记录。
;;
;; 语法
;; ----
;; (cpu-times? obj)
;;
;; 参数
;; ----
;; obj : any
;; 任意对象。
;;
;; 返回值
;; ----
;; boolean?
;; obj 是 cpu-times 记录时返回 #t，否则返回 #f。

(import (liii check) (liii psutil cpu-times))

(check-set-mode! 'report-failed)

(check-true (cpu-times? (cpu-times 1.0 0.5)))
(check-false (cpu-times? '(1.0 0.5)))
(check-false (cpu-times? 1.0))
(check-false (cpu-times? #f))
(check-false (cpu-times? "cpu-times"))

(check-report)
