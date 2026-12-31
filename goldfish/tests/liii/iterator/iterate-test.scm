;; iterate
;; 返回迭代器的下一个元素，耗尽后返回 eof-object。
;;
;; 语法
;; ----
;; (iterate iter)
;;
;; 参数
;; ----
;; iter : iterator?
;; 迭代器对象。
;;
;; 返回值
;; ----
;; any
;; 迭代器的下一个元素；迭代器耗尽后返回 eof-object。
;;
;; 说明
;; ----
;; 参数非迭代器时抛出 type-error。

(import (liii check) (liii iterator))

(check-set-mode! 'report-failed)

(let ((it (make-iterator (list 'a 'b))))
  (check (iterate it) => 'a)
  (check (iterate it) => 'b)
  (check (eof-object? (iterate it)) => #t)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator (vector 1 2 3))))
  (check (iterate it) => 1)
  (check (iterate it) => 2)
  (check (iterate it) => 3)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator "xy")))
  (check (iterate it) => #\x)
  (check (iterate it) => #\y)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator '())))
  (check (eof-object? (iterate it)) => #t)
) ;let

(check (catch 'type-error (lambda () (iterate 123)) (lambda args #t)) => #t)

(check-report)
