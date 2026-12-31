;; iterator-sequence
;; 返回迭代器正在遍历的原始序列对象。
;;
;; 语法
;; ----
;; (iterator-sequence iter)
;;
;; 参数
;; ----
;; iter : iterator?
;; 迭代器实例。
;;
;; 返回值
;; ----
;; sequence?
;; 迭代器关联的原始序列对象。
;;
;; 说明
;; ----
;; 1. 参数非迭代器时抛出 type-error。
;; 2. 返回的是原始序列对象本身，迭代过程中序列身份不变。
;; 3. 支持 openlet 上的 `iterator-sequence` 方法分派。

(import (liii check) (liii iterator))

(check-set-mode! 'report-failed)

(let ((lst (list 1 2 3))
      (it (make-iterator (list 7))))
  (check (eq? (iterator-sequence it) (iterator-sequence it)) => #t)
  (check (eq? (iterator-sequence (make-iterator lst)) lst) => #t)
) ;let

(let ((vec (vector 1 2 3)))
  (check (eq? (iterator-sequence (make-iterator vec)) vec) => #t)
)

(let ((str "ab"))
  (check (eq? (iterator-sequence (make-iterator str)) str) => #t)
  (let ((it (make-iterator str)))
    (check (iterate it) => #\a)
    (check (eq? (iterator-sequence it) str) => #t)
  ) ;let
) ;let

(check-catch 'type-error (iterator-sequence 123))
(check-catch 'type-error (iterator-sequence "abc"))
(check-catch 'type-error (iterator-sequence 'foo))
(check-catch 'type-error (iterator-sequence (cons 1 2)))
(check-catch 'type-error (iterator-sequence (inlet)))

(check (iterator-sequence (openlet (inlet 'iterator-sequence (lambda args 42)))) => 42)

(check-report)
