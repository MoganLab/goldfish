;; S7 核心模块拆分性能守护基线场景
;; 用法：bin/gf bench/s7-split-bench.scm
;; 输出：每行 `<metric-name>: <median-seconds>`，共 5 轮取中位数，供 compare_bench.js 做同机 A/B 对比。
;; 覆盖场景：GC 分配压力、端口字符串读取、数值算术与三角、闭包应用、通用序列与列表遍历。

(import (liii base) (liii hash-table) (liii list) (liii timeit) (scheme base) (scheme write))

(define (median xs)
  (let ((sorted (sort! (append xs '()) <)))
    (list-ref sorted (quotient (length sorted) 2))))

(define (measure label reps proc)
  (let ((samples '()))
    (let loop ((i 0))
      (when (< i 5)
        (let ((elapsed (timeit proc '() reps)))
          (set! samples (cons elapsed samples)))
        (loop (+ i 1))))
    (display label)
    (display ": ")
    (write (median samples))
    (display " sec\n")))

;; GC allocation & sweep pressure: allocate many short-lived pairs/strings/vectors in a loop.
(define (gc-pressure n)
  (let ((acc 0))
    (let loop ((i 0))
      (when (< i n)
        (let ((lst (map (lambda (x) (cons x (+ x 1))) (list 1 2 3 4 5 6 7 8))))
          (set! acc (+ acc (length lst))))
        (loop (+ i 1))))
    acc))

;; String port read/write roundtrip.
(define (string-port-roundtrip n)
  (let ((s (make-string 64 #\a)))
    (let loop ((i 0) (sum 0))
      (if (>= i n)
          sum
          (let* ((out (open-output-string))
                 (_ (display s out))
                 (str (get-output-string out))
                 (in (open-input-string str))
                 (line (read-line in)))
            (loop (+ i 1) (+ sum (string-length line))))))))

;; Numeric tower: exact/inexact arithmetic and mixed comparisons.
(define (numeric-loop n)
  (let loop ((i 0) (s 0))
    (if (>= i n)
        s
        (loop (+ i 1)
              (+ s (quotient (* i 7) 3) (remainder i 13))))))

;; Generic closure calls via apply / map / for-each on closures and c-functions.
(define (add3 a b c) (+ a b c))
(define (closure-apply-loop n)
  (let ((acc 0))
    (let loop ((i 0))
      (when (< i n)
        (set! acc (+ acc (apply add3 (list 1 2 3))))
        (for-each (lambda (x) (set! acc (+ acc x))) '(1 2 3 4 5))
        (loop (+ i 1))))
    acc))

;; List traversal with list-ref / length (no modulo overhead).
(define list-sample (make-list 100 3))
(define (list-ref-loop n)
  (let loop ((i 0) (s 0))
    (if (>= i n)
        s
        (loop (+ i 1) (+ s (list-ref list-sample (remainder i 100)) (length list-sample))))))

;; Hash table reference/set! loop.
(define ht-sample (make-hash-table))
(define (hash-loop n)
  (let loop ((i 0))
    (when (< i n)
      (hash-table-set! ht-sample (remainder i 256) i)
      (hash-table-ref ht-sample (remainder i 256))
      (loop (+ i 1))))
  (hash-table-ref ht-sample 0))

(measure "gc-pressure" 10 (lambda () (gc-pressure 20000)))
(measure "string-port" 10 (lambda () (string-port-roundtrip 3000)))
(measure "numeric-loop" 10 (lambda () (numeric-loop 200000)))
(measure "closure-apply" 10 (lambda () (closure-apply-loop 40000)))
(measure "list-traversal" 10 (lambda () (list-ref-loop 20000)))
(measure "hash-table" 10 (lambda () (hash-loop 20000)))
