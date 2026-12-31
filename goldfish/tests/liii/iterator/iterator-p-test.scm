;; iterator?
;; 判断对象是否为迭代器。
;;
;; 语法
;; ----
;; (iterator? obj)
;;
;; 参数
;; ----
;; obj : any
;; 待判断的对象。
;;
;; 返回值
;; ----
;; boolean?
;; 若 obj 是迭代器则返回 #t，否则返回 #f。

(import (liii check) (liii iterator))

(check-set-mode! 'report-failed)

(check (iterator? (make-iterator (list 1 2 3))) => #t)
(check (iterator? (make-iterator (vector 1 2 3))) => #t)
(check (iterator? (make-iterator "abc")) => #t)
(check (iterator? (make-iterator '())) => #t)

(check (iterator? '()) => #f)
(check (iterator? '(1 2 3)) => #f)
(check (iterator? (vector 1 2 3)) => #f)
(check (iterator? "abc") => #f)
(check (iterator? 123) => #f)
(check (iterator? #t) => #f)
(check (iterator? #f) => #f)
(check (iterator? 'iterator) => #f)
(check (iterator? (inlet)) => #f)
(check (iterator? (openlet (inlet 'x 1))) => #f)
(check (iterator? (openlet (inlet 'iterator? (lambda args #t)))) => #t)

(check-report)
