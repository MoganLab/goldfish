;; varlet
;; 将若干绑定添加到 target-let，并返回 target-let 自身。
;;
;; 语法
;; ----
;; (varlet target-let symbol value)
;; (varlet target-let (symbol . value))
;; (varlet target-let other-let)
;;
;; 参数
;; ----
;; target-let : let?
;; 要添加绑定的目标 let。
;;
;; symbol : symbol?
;; 绑定名。
;;
;; value : any
;; 绑定值。
;;
;; other-let : let?
;; 另一个 let，其所有绑定会被合并到 target-let。
;;
;; 返回值
;; ------
;; let?
;; 返回 target-let（已被就地修改）。
;;
;; 说明
;; ----
;; varlet 就地修改 target-let：把新绑定直接合并进去，
;; 返回的就是 target-let 本身（eq? 为 #t）。
;; 这与 sublet 不同：sublet 创建新 let，不改父。


;; varlet 把绑定添加到 target-let，并返回同一对象

(import (liii check))
(import (liii let))
(import (scheme base))


(check-set-mode! 'report-failed)

(check
  (let ((e (inlet 'a 1)))
    (eq? (varlet e 'b 2) e)
  ) ;let
  =>
  #t
) ;check


;; varlet 添加的绑定可通过 let-ref 访问
(check
  (let ((e (inlet 'a 1)))
    (varlet e 'b 99)
    (let-ref e 'b)
  ) ;let
  =>
  99
) ;check


;; varlet 保留原有绑定
(check
  (let ((e (inlet 'a 1)))
    (varlet e 'b 2)
    (let-ref e 'a)
  ) ;let
  =>
  1
) ;check


;; varlet 合并另一个 let 的所有绑定
(check
  (let ((target (inlet 'a 1)) (source (inlet 'b 2 'c 3)))
    (varlet target source)
    (length target)
  ) ;let
  =>
  3
) ;check


;; varlet 接受点对形式 (symbol . value)
(check
  (let ((e (inlet)))
    (varlet e (cons 'x 99))
    (let-ref e 'x)
  ) ;let
  =>
  99
) ;check

;; 多层 let 遮蔽：慢路径查找外层的值，不越过内层同名绑定
(let ((x 'outer))
  (let ((f (lambda (a) (let ((b 2)) (list x a b)))))
    (check (f 1) => '(outer 1 2))
    (check (f 1) => '(outer 1 2))
    (check (let ((x 'inner)) (f 9)) => '(outer 9 2))
    (check (f 3) => '(outer 3 2))
  ) ;let
) ;let

;; 内层参数名与外层缓存符号同名：内层调用改变 symbol_id 后外层仍读到正确绑定
(let ((obj 'outer-obj))
  (let ((f (lambda () (let ((a 1)) obj))))
    (let ((shadow (lambda (obj) (list obj))))
      (check (f) => 'outer-obj)
      (check (shadow 111) => '(111))
      (check (f) => 'outer-obj)
    ) ;let
  ) ;let
) ;let

;; set! 修改已缓存 slot 的值（缓存记录 slot 引用而非值快照）
(let ((x 1))
  (let ((f (lambda (a) (let ((b 0)) (+ x a b)))))
    (check (f 0) => 1)
    (set! x 100)
    (check (f 0) => 100)
  ) ;let
) ;let

;; varlet 前插：向已缓存的中间 let 前插同名符号，头指针变化使缓存自动失效
(let ((x 'outer-val))
  ((lambda (a)
     (let ((cap-a (curlet)))
       (let ((f (lambda () (let ((b 2)) (list x b)))))
         (check (f) => '(outer-val 2))
         (check (f) => '(outer-val 2))
         (varlet cap-a 'x 'shadow-val)
         (check (f) => '(shadow-val 2))
         (check x => 'shadow-val)
       ) ;let
     ) ;let
   ) ;lambda
   1
  ) ;
) ;let

;; varlet 合并另一个 let 的绑定（以及 let 上的 append 生成新环境）
(let ((dst (inlet 'k1 1)))
  (varlet dst (inlet 'k1 2 'k2 3))
  (check (let-ref dst 'k1) => 2)
  (check (let-ref dst 'k2) => 3)
) ;let
(check (let-ref (append (inlet 'a 10) (inlet 'b 20)) 'b) => 20)

;; cutlet 删除中间槽位（头指针不变，依赖显式失效钩子）
(let ((x 'outer-val))
  ((lambda (a)
     (let ((cap-a (curlet)))
       (let ((f (lambda () (let ((b 2)) x))))
         (varlet cap-a 'x 'shadow-val)
         (check (f) => 'shadow-val)
         (cutlet cap-a 'x)
         (check (f) => 'outer-val)
       ) ;let
     ) ;let
   ) ;lambda
   1
  ) ;
) ;let
(let ((env (inlet 'm1 11 'm2 22 'm3 33)))
  (cutlet env 'm2)
  (check (defined? 'm2 env) => #f)
  (check (let-ref env 'm1) => 11)
) ;let

;; GC 后失效：预热缓存后触发大量 GC，缓存中的指针不得指向已回收复用的单元
(let ((p 777))
  (let ((f (lambda (a) (let ((q 1)) (+ p a q)))))
    (check (f 0) => 778)
    (let loop
      ((i 0))
      (when (< i 50000)
        (list (make-vector 8 i) (cons i (list i)) (string-copy "abcdefgh"))
        (loop (+ i 1))
      ) ;when
    ) ;let
    (check (f 0) => 778)
  ) ;let
) ;let

;; 未绑定变量：反复查找仍抛 unbound-variable 错误
(let ((f
        (lambda (a)
          (let ((b 0))
            (eval (string->symbol "unbound-sym-for-lookup-memo-test") (curlet))
          ) ;let
        ) ;lambda
      ) ;f
     ) ;
  (let loop
    ((i 0))
    (when (< i 5)
      (check (catch 'unbound-variable (lambda () (f i)) (lambda args 'caught))
        =>
        'caught
      ) ;check
      (loop (+ i 1))
    ) ;when
  ) ;let
) ;let

(define memo-outlet-pair
  (let ((x 'outer-val))
    ((lambda (a) (let ((cap-a (curlet))) (list (lambda () (let ((b 2)) x)) cap-a)))
     1
    ) ;
  ) ;let
) ;define

(define memo-outlet-f (car memo-outlet-pair))

(define memo-outlet-cap (cadr memo-outlet-pair))
(check (memo-outlet-f) => 'outer-val)
(check (memo-outlet-f) => 'outer-val)
(set! (outlet memo-outlet-cap) (inlet 'x 'rewired))
(check (memo-outlet-f) => 'rewired)

;; cutlet 删除非首 slot：let_slots 头指针不变，被删 slot 未走 GC，memo 不得继续返回其旧值
;; inlet 的 outlet 是 rootlet，外层同名绑定先放到 rootlet

(varlet (rootlet) 'memo-cutlet-target 'from-root)

(define memo-cutlet-b (inlet 'memo-cutlet-a 1 'memo-cutlet-target 'found-in-b))

(define memo-cutlet-f
  (with-let memo-cutlet-b (lambda () (let ((u 1)) memo-cutlet-target)))
) ;define

;; 在别处新建绑定抢走 symbol_id，使 memo-cutlet-f 走慢路径

(define memo-cutlet-thief-1 (inlet 'memo-cutlet-target 'thief-1))
(check (memo-cutlet-f) => 'found-in-b)
(check (memo-cutlet-f) => 'found-in-b)
(cutlet memo-cutlet-b 'memo-cutlet-target)
(check (memo-cutlet-f) => 'from-root)
(check (memo-cutlet-f) => 'from-root)
;; 再次用新环境恢复 symbol_id 到比 memo-cutlet-b 更新的环境，使快路径不命中

(define memo-cutlet-thief-2 (inlet 'memo-cutlet-target 'thief-2))
(check (memo-cutlet-f) => 'from-root)

;; cutlet 删除遮蔽 slot 后应回退到外层同名绑定，而非继续返回缓存中的被删 slot
;; 注意 inlet 的 outlet 是 rootlet，因此外层同名绑定放到 rootlet 上
(varlet (rootlet) 'memo-cutlet-outer 555)

(define memo-cutlet-b2 (inlet 'memo-cutlet-x 9 'memo-cutlet-outer 123))

(define memo-cutlet-f2
  (with-let memo-cutlet-b2 (lambda () (let ((u 1)) memo-cutlet-outer)))
) ;define

(define memo-cutlet-thief-3 (inlet 'memo-cutlet-outer 'thief-3))
(check (memo-cutlet-f2) => 123)
(check (memo-cutlet-f2) => 123)
(cutlet memo-cutlet-b2 'memo-cutlet-outer)
(check (memo-cutlet-f2) => 555)

;; 超过 MAX_INNER 的深层内层 let：memo 不缓存，内层同名绑定切换仍即时生效

(define memo-deep-thief (inlet 'memo-deep-sym 'thief-deep))

(define memo-deep-f
  (let ((memo-deep-sym 'outer-deep))
    (lambda (shadow)
      (let ((a1 1))
        (let ((a2 2))
          (let ((a3 3))
            (let ((a4 4))
              (if shadow (let ((memo-deep-sym 'inner-deep)) memo-deep-sym) memo-deep-sym)
            ) ;let
          ) ;let
        ) ;let
      ) ;let
    ) ;lambda
  ) ;let
) ;define
(check (memo-deep-f #f) => 'outer-deep)
(check (memo-deep-f #f) => 'outer-deep)
(check (memo-deep-f #t) => 'inner-deep)
(check (memo-deep-f #f) => 'outer-deep)

(check-report)
