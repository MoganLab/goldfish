;; varlet
;; 向环境（let）中添加绑定；同名绑定前插或合并，符号查找缓存必须随环境结构变化正确失效。
;;
;; 语法
;; ----
;; (varlet let sym val ...)
;; (varlet let other-let)
;;
;; 参数
;; ----
;; let : let?
;; 目标环境。
;;
;; 返回值
;; ----
;; let?
;; 返回目标环境。

(import (liii check))
(import (scheme base))

(check-set-mode! 'report-failed)

;; 1. 多层 let 遮蔽：慢路径（symbol_id 不匹配）查找外层的值，不越过内层同名绑定
(let ((x 'outer))
  (let ((f (lambda (a) (let ((b 2)) (list x a b)))))
    (check (f 1) => '(outer 1 2))
    (check (f 1) => '(outer 1 2))
    (check (let ((x 'inner)) (f 9)) => '(outer 9 2))
    (check (f 3) => '(outer 3 2))
  ) ;let
) ;let

;; 2. 内层参数名与外层缓存符号同名（如谓词链 obj）：内层调用改变 symbol_id 后外层仍读到正确绑定
(let ((obj 'outer-obj))
  (let ((f (lambda () (let ((a 1)) obj))))
    (let ((shadow (lambda (obj) (list obj))))
      (check (f) => 'outer-obj)
      (check (shadow 111) => '(111))
      (check (f) => 'outer-obj)
    ) ;let
  ) ;let
) ;let

;; 3. set! 修改已缓存 slot 的值（缓存记录 slot 引用而非值快照）
(let ((x 1))
  (let ((f (lambda (a) (let ((b 0)) (+ x a b)))))
    (check (f 0) => 1)
    (set! x 100)
    (check (f 0) => 100)
  ) ;let
) ;let

;; 4. varlet 前插：向已缓存的中间 let 前插同名符号，头指针变化使缓存自动失效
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

;; 5. varlet 合并另一个 let 的绑定（以及 let 上的 append 生成新环境）
(let ((dst (inlet 'k1 1)))
  (varlet dst (inlet 'k1 2 'k2 3))
  (check (let-ref dst 'k1) => 2)
  (check (let-ref dst 'k2) => 3)
) ;let
(check (let-ref (append (inlet 'a 10) (inlet 'b 20)) 'b) => 20)

;; 6. cutlet 删除中间槽位（头指针不变，依赖显式失效钩子）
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

;; 7. GC 后失效：预热缓存后触发大量 GC，缓存中的指针不得指向已回收复用的单元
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

;; 8. 未绑定变量：反复查找仍抛 unbound-variable 错误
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

(check-report)
