;; (*s7* 'gc-mark-time) / (*s7* 'gc-sweep-time) 分项计时探针测试：
;; 断言计数关系与单调性，不断言耗时数值（CI 机器抖动会让时间断言不稳定）。
(import (liii check) (scheme base))

(check-set-mode! 'report-failed)

(define (gc-info-calls)
  (car (*s7* 'gc-info))
) ;define

(define (gc-info-total-time)
  (cadr (*s7* 'gc-info))
) ;define

;; 字段存在、非负整数、只读，且 gc-info 仍返回三元列表。
(let ((mark0 (*s7* 'gc-mark-time))
      (sweep0 (*s7* 'gc-sweep-time))
      (info (*s7* 'gc-info))
     ) ;
  (check-true (integer? mark0))
  (check-true (integer? sweep0))
  (check-true (>= mark0 0))
  (check-true (>= sweep0 0))
  (check (= (length info) 3) => #t)
  (check-catch 'immutable-error (set! (*s7* 'gc-mark-time) 1))
  (check-catch 'immutable-error (set! (*s7* 'gc-sweep-time) 1))
) ;let

;; 显式触发多轮 GC：计数关系 mark + sweep == gc total-time delta，
;; 且 gc 调用次数同步增加。时钟单位与 gc-info 一致。
(let* ((mark0 (*s7* 'gc-mark-time))
       (sweep0 (*s7* 'gc-sweep-time))
       (total0 (gc-info-total-time))
       (calls0 (gc-info-calls))
      ) ;
  (do ((i 0 (+ i 1)))
    ((= i 30))
    (gc)
  ) ;do
  (let ((mark-delta (- (*s7* 'gc-mark-time) mark0))
        (sweep-delta (- (*s7* 'gc-sweep-time) sweep0))
        (total-delta (- (gc-info-total-time) total0))
        (calls-delta (- (gc-info-calls) calls0))
       ) ;
    (check calls-delta => 30)
    (check-true (>= mark-delta 0))
    (check-true (>= sweep-delta 0))
    ;; 每次 GC 都会用 my_clock 记录起止，存在非零耗时。
    (check-true (> total-delta 0))
    (check (= (+ mark-delta sweep-delta) total-delta) => #t)
  ) ;let
) ;let*

;; 手动 reset gc-info（(*s7* 'gc-info) 设为 #f 或 (new-total new-calls)）后，
;; 分项计数器不会被清零，仍单调不减。
(let ((mark-before (*s7* 'gc-mark-time)) (sweep-before (*s7* 'gc-sweep-time)))
  (set! (*s7* 'gc-info) #f)
  (check (= (gc-info-calls) 0) => #t)
  (check (= (gc-info-total-time) 0) => #t)
  (check (>= (*s7* 'gc-mark-time) mark-before) => #t)
  (check (>= (*s7* 'gc-sweep-time) sweep-before) => #t)
) ;let

;; 分配垃圾触发自然 GC（不手动调 gc）时，分项计数也正常累加。
(let* ((calls0 (gc-info-calls))
       (total0 (gc-info-total-time))
       (mark0 (*s7* 'gc-mark-time))
       (sweep0 (*s7* 'gc-sweep-time))
      ) ;
  (let loop
    ((i 0))
    (when (< i 200000)
      (cons i i)
      (loop (+ i 1))
    ) ;when
  ) ;let
  (let ((total-delta (- (gc-info-total-time) total0)))
    (check-true (>= (- (gc-info-calls) calls0) 1))
    (check-true (>= (- (*s7* 'gc-mark-time) mark0) 0))
    (check-true (>= (- (*s7* 'gc-sweep-time) sweep0) 0))
    (check
      (= (+ (- (*s7* 'gc-mark-time) mark0) (- (*s7* 'gc-sweep-time) sweep0))
        total-delta
      ) ;=
      =>
      #t
    ) ;check
  ) ;let
) ;let*

(check-report)
