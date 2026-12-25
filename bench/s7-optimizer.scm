;; S7 优化器（基于 opt_info 的类型特化）性能基准
;; 覆盖整数循环、浮点循环、向量读写、for-each、map、排序比较器和尾递归。
;; 每个场景重复 5 轮输出中位数（秒），用于优化器拆分前后对比。

(import (liii base) (liii list) (liii timeit) (scheme base) (scheme write))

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

(define (int-loop n)
  (do ((i 0 (+ i 1))
       (s 0 (+ s i)))
      ((= i n) s)))

(define (float-loop n)
  (do ((i 0.0 (+ i 1.0))
       (s 0.0 (+ s (* i 0.5))))
      ((>= i n) s)))

(define bench-vec (make-vector 10000 0))

(define (vector-loop n)
  (do ((i 0 (+ i 1)))
      ((= i n) (vector-ref bench-vec 0))
    (vector-set! bench-vec (modulo i 10000) (+ (vector-ref bench-vec (modulo i 10000)) 1))))

(define bench-list (iota 1000 0))
(define bench-nums (iota 1000 1))

(define (map-for-each-loop)
  (let ((acc '()))
    (for-each (lambda (x) (set! acc (cons (+ x 1) acc))) bench-nums)
    (map (lambda (x) (* x 2)) bench-list)))

(define (sort-loop)
  (let ((lst (iota 500 0)))
    (sort! lst (lambda (a b) (< b a)))
    (length lst)))

(define (tail-rec-loop n)
  (let loop ((i n) (s 0))
    (if (= i 0)
      s
      (loop (- i 1) (+ s i)))))

(measure "int-do-loop       " 20 (lambda () (int-loop 200000)))
(measure "float-do-loop     " 20 (lambda () (float-loop 200000)))
(measure "vector-loop       " 10 (lambda () (vector-loop 100000)))
(measure "map-for-each      " 200 map-for-each-loop)
(measure "sort-comparator   " 200 sort-loop)
(measure "tail-recursion    " 20 (lambda () (tail-rec-loop 200000)))
