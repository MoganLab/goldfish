;; make-iterator
;; 为序列创建迭代器。
;;
;; 语法
;; ----
;; (make-iterator seq [carrier])
;;
;; 参数
;; ----
;; seq : sequence?
;; 可迭代的序列，例如列表、向量、字符串、哈希表或 let 环境。
;; carrier : any?
;; 可选的迭代载体，默认使用 seq 本身。
;;
;; 返回值
;; ----
;; iterator?
;; 新创建的迭代器对象，可配合 iterate 与 iterator-at-end? 使用。
;;
;; 说明
;; ----
;; 参数非可迭代序列时抛出 type-error。

(import (liii check) (liii iterator))

(check-set-mode! 'report-failed)

(let ((it (make-iterator (list 1 2 3))))
  (check (iterator? it) => #t)
  (check (iterate it) => 1)
  (check (iterate it) => 2)
  (check (iterate it) => 3)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator (vector 'a 'b))))
  (check (iterator? it) => #t)
  (check (iterate it) => 'a)
  (check (iterate it) => 'b)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator "xy")))
  (check (iterator? it) => #t)
  (check (iterate it) => #\x)
  (check (iterate it) => #\y)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator (hash-table 'a 1 'b 2))))
  (check (iterator? it) => #t)
  (check (pair? (iterate it)) => #t)
  (check (pair? (iterate it)) => #t)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator (inlet 'a 1 'b 2))))
  (check (iterator? it) => #t)
  (check (pair? (iterate it)) => #t)
  (check (pair? (iterate it)) => #t)
  (check (eof-object? (iterate it)) => #t)
) ;let

(let ((it (make-iterator '())))
  (check (iterator? it) => #t)
  (check (eof-object? (iterate it)) => #t)
) ;let

(check (catch 'type-error (lambda () (make-iterator 123)) (lambda args #t)) => #t)
(check (catch 'type-error (lambda () (make-iterator #f)) (lambda args #t)) => #t)

(check-report)
