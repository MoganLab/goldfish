;; 闭包参数遮蔽尾位置 let、funclet 复用与自由变量查找快路径的语义回归测试。
;; 覆盖：
;;   1. 闭包顶层尾位置 (let ((x ...)) ...) 同名遮蔽自身参数时的值语义与递归结果；
;;   2. 内层捕获该变量的闭包逃逸时不得被后续调用覆写（独立环境快照）；
;;   3. 对捕获参数 set! 的闭包语义，以及多个闭包实例之间的可变状态隔离；
;;   4. 尾递归 / 互尾递归深度、let* 内层变量遮蔽与自由变量查找；
;;   5. funclet / curlet / outlet / with-let / call/cc / call-with-exit 存在时不做原地参数槽覆盖；
;;   6. 自由变量查找（多层闭包捕获、内部 define 互相引用、重绑定遮蔽）。

(import (liii check) (scheme base))

(check-set-mode! 'report-failed)

;; 1. 参数同名尾位置 let：uploop 风格步进与返回值

(define (uploop-like i right)
  (let ((i (+ i 1)))
    (if (< i right) (uploop-like i right) (list i))
  ) ;let
) ;define

(check (uploop-like 0 5) => '(5))
(check (uploop-like 0 6) => '(6))
(check (uploop-like 3 3) => '(4))

;; 非同名绑定、非 fx 初始化、非常尾 let 均应保持标准 let 语义

(define (non-shadow-let i)
  (let ((j (+ i 1)))
    (+ i j)
  ) ;let
) ;define

(check (non-shadow-let 4) => 9)

(define (non-fx-let i)
  (let ((i (if (< i 0) (- 0 i) i)))
    (+ i 1)
  ) ;let
) ;define

(check (non-fx-let -5) => 6)
(check (non-fx-let 5) => 6)

;; 2. 内层闭包捕获参数并逃逸：外层遮蔽 let 不得污染已捕获的变量环境

(define (escape-capture i)
  (let ((saved (lambda () i)))
    (let ((i (+ i 1)))
      (list saved (lambda () i))
    ) ;let
  ) ;let
) ;define

(let* ((r (escape-capture 10)) (f0 (car r)) (f1 (cadr r)))
  (check (f0) => 10)
  (check (f1) => 11)
  (escape-capture 20)
  (check (f0) => 10)
  (check (f1) => 11)
) ;let*

;; 捕获参数的内层 lambda 存放在局部变量里再返回，同样不可共享可变状态

(define (make-adder-base n)
  (let ((inc (lambda (x) (+ n x))))
    (let ((n (+ n 1)))
      (cons inc n)
    ) ;let
  ) ;let
) ;define

(let ((a (make-adder-base 10)) (b (make-adder-base 100)))
  (check ((car a) 0) => 10)
  (check (cdr a) => 11)
  (check ((car b) 0) => 100)
  (check (cdr b) => 101)
  (check (eq? (car a) (car b)) => #f)
) ;let

;; 3. 参数 set! 与多实例状态隔离

(define (counter-maker start)
  (lambda () (set! start (+ start 1)) start)
) ;define

(let ((c1 (counter-maker 0)) (c2 (counter-maker 0)))
  (check (c1) => 1)
  (check (c1) => 2)
  (check (c2) => 1)
  (check (c1) => 3)
) ;let

;; 4. 深尾递归（必须 TCO，不得爆栈）与 let* 遮蔽下的自由变量查找

(define (deep-tail n acc)
  (let ((n (+ n 0)))
    (if (= n 0) acc (deep-tail (- n 1) (+ acc 1)))
  ) ;let
) ;define

(check (deep-tail 50000 0) => 50000)

(letrec ((even?
           (lambda (n) (if (= n 0) #t (odd? (- n 1))))
         ) ;even?
         (odd?
           (lambda (n) (if (= n 0) #f (even? (- n 1))))
         ) ;odd?
        ) ;
  (check (even? 100000) => #t)
  (check (odd? 100001) => #t)
) ;letrec

(let ((outer 42))
  (let* ((x (+ outer 1)) (y (+ x outer)))
    (check x => 43)
    (check y => 85)
  ) ;let*
) ;let

;; 5. call/cc、funclet、curlet / with-let 观察：不得因参数槽原地更新而串值

(define (with-callcc-shadow i)
  (let ((k #f))
    (let ((v
            (call-with-current-continuation
              (lambda (cont) (let ((i (+ i 10))) (if (= i 15) (cont 'early) i)))
            ) ;call-with-current-continuation
          ) ;v
         ) ;
      (list v i)
    ) ;let
  ) ;let
) ;define

(check (with-callcc-shadow 5) => '(early 5))

;; funclet 返回当前闭包的 funclet 环境，遮蔽参数在内层 let 中的值不被共享
(let ((env ((lambda (x) (let ((x (+ x 1))) (curlet))) 3)))
  (check (let-ref env 'x) => 4)
) ;let
(let ((env2 ((lambda (x) (let ((x (+ x 2))) (let ((y x)) (curlet)))) 3)))
  (check (let-ref env2 'y) => 5)
  (check (let-ref env2 'x) => 5)
) ;let

;; funclet 返回闭包环境时，外部观察到的局部变量仍符合 let 遮蔽规则
(let ((env ((lambda (x) (let ((x (+ x 1))) (curlet))) 7)))
  (check (let-ref env 'x) => 8)
) ;let

(define (curlet-inside-shadow i)
  (let ((i (+ i 1)))
    (list i (let-ref (curlet) 'i))
  ) ;let
) ;define

(check (curlet-inside-shadow 5) => '(6 6))

;; call-with-exit 不触发参数槽错误复用
(let ((r
        (call-with-exit
          (lambda (exit) ((lambda (x) (let ((x (+ x 1))) (if (> x 5) (exit x) x))) 10))
        ) ;call-with-exit
      ) ;r
     ) ;
  (check r => 11)
) ;let

;; 6. 内部 define 闭包与自由变量多层查找、同名遮蔽

(define (nested-defs a)
  (define (inner1 x)
    (+ x a)
  ) ;define
  (define (inner2 y)
    (inner1 (* 2 y))
  ) ;define
  (inner2 a)
) ;define

(check (nested-defs 5) => 15)

(define (shadowed-free-var v)
  (let ((f (lambda () v)))
    (let ((v (+ v 1)))
      (list (f) v)
    ) ;let
  ) ;let
) ;define

(check (shadowed-free-var 8) => '(8 9))

;; 7. HOP_SAFE_CLOSURE_AA_A（两参数安全闭包 + 两非符号参数 + 单表达式闭包体）
;; 重入同一闭包对象时，let_id 必须在参数求值完成后再分配，避免内外层 id 倒挂。

(define (aa-a-reenter a b)
  (+ a b)
) ;define

;; 内层调用在闭包体内直接嵌套（(f (f 1 2) (f 3 4))），外层参数求值会重入同一闭包对象。

(define (aa-a-nested-call a b)
  (aa-a-reenter (aa-a-reenter a b) (aa-a-reenter (+ a 1) (+ b 1)))
) ;define

(let ((a 1000) (b 2000))
  (let loop
    ((k 0))
    (when (< k 200)
      (aa-a-nested-call a b)
      (loop (+ k 1))
    ) ;when
  ) ;let
) ;let

(check (aa-a-nested-call 1 2) => 8)
(check (aa-a-reenter (aa-a-reenter 1 2) (aa-a-reenter 3 4)) => 10)

;; 符号实参路径（HOP_SAFE_CLOSURE_SS_A 等）：实参为局部变量符号而非非符号表达式。

(define (aa-a-sym-call a b)
  (+ a b)
) ;define

(check (let ((x 1) (y 2)) (aa-a-sym-call x y)) => 3)
(check (let ((x 1) (y 2)) (aa-a-sym-call x (aa-a-sym-call y x))) => 4)

(check-report)
