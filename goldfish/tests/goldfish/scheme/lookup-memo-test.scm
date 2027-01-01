;; lookup memo 深层自由变量缓存与非缓存路径隔离回归测试。
;; 背景：s7 慢路径变量查找的 memo 缓存此前 MAX_INNER=2 且非缓存查询会清空哈希桶，
;; 导致 simplex 等深层闭包环境基准出现性能回退。
;; 本测试固化以下语义：
;;   1. 多层内层 let 之上的自由变量在反复读取、内层同名遮蔽切换时始终正确；
;;   2. 不同深度（含超过 MAX_INNER 的不可缓存深度）的闭包交错调用互不污染；
;;   3. varlet 向环境中前插同名绑定后缓存立即失效；
;;   4. 多轮 GC 与闭包创建销毁后，深层自由变量仍读取正确值。

(import (liii check) (scheme base))

(check-set-mode! 'report-failed)

(define (wrap-lets depth inner-expr)
  (let loop
    ((k 1) (expr inner-expr))
    (if (> k depth)
      expr
      (loop (+ k 1)
        (list 'let
          (list
            (list (string->symbol (string-append "pad" (number->string k))) k)
          ) ;list
          expr
        ) ;list
      ) ;loop
    ) ;if
  ) ;let
) ;define

;; 在 inlet 环境上求值闭包：闭包体内多层 let 的自由变量 deep-free
;; 位于词法环境的深层 let 上，查找会走慢路径。

(define (make-deep-reader outer-val n-layers)
  (let* ((env (inlet 'deep-free outer-val))
         (body
           (wrap-lets n-layers '(if shadow
                                  (let ((deep-free -100)) deep-free)
                                  deep-free))
         ) ;body
        ) ;
    (eval (list 'lambda '(shadow) body) env)
  ) ;let*
) ;define

(for-each
  (lambda (n)
    (let ((f (make-deep-reader 7 n)) (g (make-deep-reader 70 n)))
      (check (f #f) => 7)
      (check (f #f) => 7)
      (check (f #t) => -100)
      (check (f #f) => 7)
      (check (g #f) => 70)
      (check (f #t) => -100)
      (check (g #f) => 70)
      (check (g #t) => -100)
      (check (f #f) => 7)
    ) ;let
  ) ;lambda
  '(1 2 3 5 8 12 20)
) ;for-each

;; 不同深度交错（模拟非缓存深链与浅层缓存同桶竞争）
(let ((deep-f (make-deep-reader 1000 15)) (shallow-f (make-deep-reader 200 3)))
  (check (deep-f #f) => 1000)
  (check (shallow-f #f) => 200)
  (let loop
    ((i 0))
    (when (< i 50)
      (check (deep-f #f) => 1000)
      (check (shallow-f #f) => 200)
      (check (shallow-f #t) => -100)
      (loop (+ i 1))
    ) ;when
  ) ;let
) ;let

;; varlet 前插同名绑定使环境槽表头指针变化，缓存不得返回陈旧值
(let* ((env (inlet 'deep-free 'outer-val))
       (proc
         (eval (list 'lambda '(shadow) (wrap-lets 6 '(list deep-free shadow))) env)
       ) ;proc
      ) ;
  (check (proc #f) => '(outer-val #f))
  (check (proc #f) => '(outer-val #f))
  (varlet env 'deep-free 'injected-val)
  (check (proc #f) => '(injected-val #f))
) ;let*

;; 多轮 GC 后大量闭包销毁、新闭包复用内存，深层自由变量值仍正确
(let loop
  ((round 0))
  (when (< round 15)
    (let ((procs (map (lambda (v) (make-deep-reader v 6)) '(11 22 33 44 55))))
      (when (= round 0)
        (gc)
      ) ;when
      (for-each (lambda (f expected) (check (f #f) => expected))
        procs
        '(11 22 33 44 55)
      ) ;for-each
      (gc)
      (for-each (lambda (f expected) (check (f #f) => expected))
        procs
        '(11 22 33 44 55)
      ) ;for-each
    ) ;let
    (loop (+ round 1))
  ) ;when
) ;let

;; 5. simplex 风格模式：外层变量在多层嵌套 do/lambda 中被高频读取，
;; 伴随短生命周期内层闭包与内层同名变量穿插。

(define (simplex-like)
  (let* ((m 10.0) (nl1 6) (ip 0))
    (do ((i 0 (+ i 1)))
      ((>= i nl1) ip)
      (let ((row (+ m i)))
        (set! ip (+ row (let ((inner (lambda (k) (+ k m row)))) (inner i))))
      ) ;let
    ) ;do
  ) ;let*
) ;define

(check (= (simplex-like) 45.0) => #t)

(check-report)
