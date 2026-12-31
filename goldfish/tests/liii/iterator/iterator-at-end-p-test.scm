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
;; 参数非迭代器时抛出 type-error。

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

(check (catch 'type-error (lambda () (iterator-at-end? 123)) (lambda args #t)) => #t)
(check (catch 'type-error (lambda () (iterator-at-end? '())) (lambda args #t)) => #t)

(check-report)
