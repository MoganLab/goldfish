;; iterator-at-end?
;; 判断迭代器是否已到达末尾。
;;
;; 语法
;; ----
;; (iterator-at-end? iter)
;;
;; 参数
;; ----
;; iter : iterator?
;; 迭代器对象。
;;
;; 返回值
;; ----
;; boolean?
;; 若迭代器已到达末尾则返回 #t，否则返回 #f。
;;
;; 说明
;; ----
;; 1. 参数非迭代器时抛出 type-error。
;; 2. 与 `eof-object?` 的区别：`iterator-at-end?` 接收迭代器，在读取之前判断
;;    迭代器是否已耗尽；`eof-object?` 接收 `iterate` 返回的值，判断该值是否为
;;    EOF 对象。注意部分序列（如非空列表）取走最后一个元素后尚未确认结束，
;;    此时 `iterator-at-end?` 仍为 #f，需再读取一次得到 EOF 后才变为 #t。
;;
;; 参见: gf doc liii/iterator "iterate"

(import (liii check) (liii iterator))

(check-set-mode! 'report-failed)

(let ((it (make-iterator (list 1 2))))
  (check (iterator-at-end? it) => #f)
  (check (iterate it) => 1)
  (check (iterator-at-end? it) => #f)
  (check (iterate it) => 2)
  (check (iterator-at-end? it) => #f)
  (check (eof-object? (iterate it)) => #t)
  (check (iterator-at-end? it) => #t)
) ;let

(let ((it (make-iterator '())))
  (check (iterator-at-end? it) => #t)
) ;let

(let ((it (make-iterator (vector))))
  (check (iterator-at-end? it) => #f)
  (check (eof-object? (iterate it)) => #t)
  (check (iterator-at-end? it) => #t)
) ;let

(check-catch 'type-error (iterator-at-end? 123))
(check-catch 'type-error (iterator-at-end? '()))
(check-catch 'type-error (iterator-at-end? "abc"))
(check-catch 'type-error (iterator-at-end? (inlet)))

(check
  (iterator-at-end? (openlet (inlet 'iterator-at-end? (lambda args #t))))
  =>
  #t
) ;check

(check-report)
