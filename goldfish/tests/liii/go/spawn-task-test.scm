;; spawn-task
;; 将 (apply f args) 投递到后台 worker 线程执行，结果按任务结果协议
;; 送入指定 channel：(ok value) | (error tag args)。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;;
;; 参数
;; ----
;; f : procedure
;; 在 worker 中执行的过程。运行时通过 procedure-source 提取源码运输到 worker，
;; 词法自由变量中的可序列化数据会自动捕获运输，无需显式列出。
;;
;; args : list
;; 传给 f 的参数列表，元素须为可序列化的数据。
;;
;; ch : channel
;; 结果 channel，任务结束（无论正常返回还是抛出异常）后收到恰好一个结果对象。
;;
;; 返回值
;; ----
;; unspecified

(import (liii check) (liii string) (liii go))

(check-set-mode! 'report-failed)

;; 1. 基本调用

(define ch1 (make-chan 1))
(spawn-task (lambda (x) (* x x)) '(5) ch1)
(check (chan-recv! ch1 2000) => '(ok 25))

;; 2. 自动捕获词法自由变量

(define ch2 (make-chan 1))
(let ((offset 7))
  (spawn-task (lambda (x) (+ x offset)) '(1) ch2)
) ;let
(check (chan-recv! ch2 2000) => '(ok 8))

;; 3. 异常传递

(define ch3 (make-chan 1))
(spawn-task (lambda (x) (error 'value-error "boom" x)) '(42) ch3)
(check (chan-recv! ch3 2000) => '(error value-error ("boom" 42)))

;; 4. 参数类型校验

(define ch4 (make-chan 1))
(check-catch 'type-error (spawn-task 123 '(1) ch4))
(check-catch 'type-error (spawn-task (lambda (x) x) "not-a-list" ch4))
(check-catch 'type-error (spawn-task (lambda (x) x) '(1) "not-a-chan"))
(check-catch 'type-error (spawn-task display '(1) ch4))

;; 5. task-result-recv! 拆包与重抛

(define ch5 (make-chan 1))
(spawn-task (lambda (x) (+ x 1)) '(1) ch5)
(check (task-result-recv! ch5 2000) => 2)

(define ch6 (make-chan 1))
(spawn-task (lambda () (error 'value-error "boom")) '() ch6)
(check-catch 'value-error (task-result-recv! ch6 2000))

;; 6. 多参数过程（覆盖旧 go-apply-test 的 (lambda (a b) ...) 场景）

(define ch7 (make-chan 1))
(spawn-task (lambda (a b) (+ a b)) '(3 4) ch7)
(check (chan-recv! ch7 2000) => '(ok 7))

;; 7. worker 前导自动 import：worker 侧引用主会话已加载的库。
;; (liii base64) 不在 worker boot.scm 内，只能由前导 import 引入；
;; 覆盖旧 go-result-test 的 string-base64-encode 用例。

(import (liii base64))

(define ch8 (make-chan 1))
(spawn-task (lambda () (string-base64-encode "hi")) '() ch8)
(check (chan-recv! ch8 2000) => '(ok "aGk="))

;; 8. worker 会话同样加载 boot.scm，可使用 boot 提供的 R7RS 基础能力。
;; 覆盖旧 go-result-test 的「worker 自动 import 主会话已加载库」语义。
;; 注意：*s7* 星表不可序列化，不能作为自由变量捕获运输，故不直接读取
;; gc-resize-heap-fraction；改用 boot.scm 载入的 (scheme base) 能力间接验证
;; worker 会话已正确初始化。

(define ch9 (make-chan 1))
(spawn-task (lambda () (expt 2 10)) '() ch9)
(check (chan-recv! ch9 2000) => '(ok 1024))

;; 9. 异常任务不会拖垮线程池，后续任务照常执行。
;; 覆盖旧 go-result-test 的「异常任务后续任务仍可执行」用例。

(define ch10 (make-chan 1))
(spawn-task (lambda () 7) '() ch10)
(check (chan-recv! ch10 2000) => '(ok 7))

;; 10. 实参不可序列化：spawn 时预检并抛 type-error，错误消息指明参数序号与原因。
;; 注意：不能直接写字面量闭包进 args 让静态 arity 检查误报，统一走变量引用。

(define (st-catch-msg thunk)
  (catch #t
    (lambda () (thunk) #f)
    (lambda (tag args) (if (eq? tag 'type-error) (car args) #f))
  ) ;catch
) ;define

(define st-proc-arg (lambda (x) x))
(let ((msg
        (st-catch-msg
          (lambda () (spawn-task (lambda (f) (f 1)) (list st-proc-arg) (make-chan 1)))
        ) ;st-catch-msg
      ) ;msg
     ) ;
  (check (string? msg) => #t)
  (check (string-contains? msg "spawn-task") => #t)
  (check (string-contains? msg "argument 1") => #t)
  (check (string-contains? msg "(parameter f)") => #t)
  (check (string-contains? msg "procedure") => #t)
) ;let

;; 过程嵌套在 vector 或 list 内部同样被预检拦截
(let ((msg
        (st-catch-msg
          (lambda ()
            (spawn-task (lambda (v) v) (list (vector 1 st-proc-arg)) (make-chan 1))
          ) ;lambda
        ) ;st-catch-msg
      ) ;msg
     ) ;
  (check (and (string? msg) (string-contains? msg "argument 1") #t) => #t)
) ;let

;; 正常复合数据实参不受影响
(let ((ch (make-chan 1)))
  (spawn-task (lambda (xs v) (+ (car xs) (vector-ref v 1)))
    (list '(1 2) (vector 10 20))
    ch
  ) ;spawn-task
  (check (chan-recv! ch 2000) => '(ok 21))
) ;let

;; 11. 不可序列化自由变量被丢弃时，worker 侧 unbound-variable 富化说明原因。
;; 信封仍是长度 3 的 (error tag args)，tag 仍是 unbound-variable。

(let ((ch (make-chan 1)))
  (let ((offset 5) (fn-var (lambda (n) (+ n 100))))
    (spawn-task (lambda () (+ offset (fn-var 1))) '() ch)
  ) ;let
  (let* ((r (chan-recv! ch 2000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string? (car args)) => #t)
    (check (string-contains? (car args) "fn-var") => #t)
    (check (string-contains? (car args) "not serializable") => #t)
    (check (list-ref args 1) => 'fn-var)
    (check (list-ref args 2) => 'procedure)
  ) ;let*
) ;let

;; 顶层自递归函数：worker 侧报 unbound-variable 时同样富化说明 self-rec 未运输

(define (st-self-rec n)
  (if (= n 0) 0 (+ 1 (st-self-rec (- n 1))))
) ;define

(let ((ch (make-chan 1)))
  (spawn-task (lambda () (st-self-rec 3)) '() ch)
  (let* ((r (chan-recv! ch 2000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (list-ref args 1) => 'st-self-rec)
    (check (list-ref args 2) => 'procedure)
  ) ;let*
) ;let

;; 主会话与 worker 都不存在的符号：保持原始 unbound-variable 消息模板，不被富化
(let ((ch (make-chan 1)))
  (spawn-task/source '(lambda () st-undefined-symbol-xyz) (rootlet) '() ch)
  (let* ((r (chan-recv! ch 2000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "unbound variable ~S") => #t)
  ) ;let*
) ;let

;; 12. 环形与共享结构实参：预检按身份追踪已访问对象，不死循环、不指数爆炸。

(let ((ch (make-chan 1)) (c (cons 42 '())))
  (set-cdr! c c)
  (spawn-task (lambda (xs) (car xs)) (list c) ch)
  (check (chan-recv! ch 5000 #f) => '(ok 42))
) ;let

(let ((ch (make-chan 1)) (v (vector 77 #f)))
  (vector-set! v 1 v)
  (spawn-task (lambda (v) (vector-ref v 0)) (list v) ch)
  (check (chan-recv! ch 5000 #f) => '(ok 77))
) ;let

(let ((ch (make-chan 1)))
  (let loop
    ((i 0) (sub '(1 2)))
    (if (= i 24)
      (spawn-task (lambda (xs) (pair? xs)) (list sub) ch)
      (loop (+ i 1) (list sub sub))
    ) ;if
  ) ;let
  (check (chan-recv! ch 5000 #f) => '(ok #t))
) ;let

;; 虚部（improper list）尾部的不可序列化值仍会被预检拦截
(let ((c (cons 1 st-proc-arg)))
  (check
    (string?
      (st-catch-msg
        (lambda () (spawn-task (lambda (x) x) (list c) (make-chan 1)))
      ) ;st-catch-msg
    ) ;string?
    =>
    #t
  ) ;check
) ;let

;; 13. 捕获变量遮蔽 worker handler 中的原语名（如 assq）时，富化逻辑仍能正常执行，
;; 结果 channel 收到正确的 unbound-variable envelope 而非 handler 自身异常导致超时。
(let ((ch (make-chan 1)))
  (let ((assq 42) (custom-helper (lambda (x) x)))
    (spawn-task (lambda () (if #f (assq 'a '())) (custom-helper 1)) '() ch)
  ) ;let
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "custom-helper") => #t)
    (check (list-ref args 1) => 'custom-helper)
  ) ;let*
) ;let

;; dropped 过程名只出现在次要错误参数中：实际未定义的是 set! 的 unknown 符号，
;; 不应误报为 dropped 过程未运输，而应保留原始 unbound-variable 参数。
(let ((ch (make-chan 1)))
  (let ((helper-sec-xyz (lambda () 1)))
    (spawn-task (lambda () (if #f helper-sec-xyz) (set! unknown-xyz-sec 'helper-sec-xyz))
      '()
      ch
    ) ;spawn-task
  ) ;let
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (list-ref args 1) => 'unknown-xyz-sec)
    (check (list-ref args 3) => 'helper-sec-xyz)
  ) ;let*
) ;let

;; dropped 过程名与 worker 诊断 handler 内部局部绑定同名（如 loop、xs、tag、args、drop-list）
;; 不应被 (defined? ...) 误判为 worker 已定义，仍应富化说明未运输原因。
(for-each
  (lambda (name)
    (let ((ch (make-chan 1)))
      (let ((env (inlet name (lambda () 1))))
        (spawn-task/source
          `(lambda ,() (,name))
          env
          '()
          ch
        ) ;spawn-task/source
      ) ;let
      (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
        (check (task-result-error-tag r) => 'unbound-variable)
        (check (list-ref args 1) => name)
        (check (list-ref args 2) => 'procedure)
      ) ;let*
    ) ;let
  ) ;lambda
  '(loop xs tag args drop-list)
) ;for-each

;; s7 内建引用 #_car / #_if 由序列化器转换为符号，预检放行；普通闭包仍拒绝。
(let ((ch (make-chan 1)))
  (spawn-task (lambda (x) (list (car x) (cadr x))) (list (list #_car #_if)) ch)
  (check (task-result-recv! ch 5000) => '(car if))
) ;let

(let ((ch (make-chan 1)))
  (spawn-task (lambda (x) (symbol? (car x))) (list '(#_car)) ch)
  (check (task-result-recv! ch 5000) => #t)
) ;let

(check-catch 'type-error
  (spawn-task (lambda (x) x) (list (list (lambda (z) z))) (make-chan 1))
) ;check-catch

;; 14. 捕获变量名为 rootlet 时，handler 解析根环境不被遮蔽：
;; (a) 无关异常（division-by-zero）保留原始异常参数，不被 handler 内部异常参数污染；
;; (b) unbound-variable 异常（含其他不可序列化自由变量富化场景）正常工作。
(let ((ch (make-chan 1)))
  (let ((rootlet 42))
    (spawn-task (lambda () (if #f rootlet) (/ 1 0)) '() ch)
  ) ;let
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'division-by-zero)
    (check args => '("~A: division by zero, (~A ~S ~S)" / / 1 0))
  ) ;let*
) ;let

(let ((ch (make-chan 1)))
  (let ((rootlet 42))
    (spawn-task (lambda () (if #f rootlet) st-undefined-with-rootlet) '() ch)
  ) ;let
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (list-ref args 1) => 'st-undefined-with-rootlet)
    (check (string-contains? (car args) "unbound variable ~S") => #t)
  ) ;let*
) ;let

(let ((ch (make-chan 1)))
  (let ((rootlet 42) (rootlet-helper (lambda (n) (+ n 1))))
    (spawn-task (lambda () (if #f rootlet) (rootlet-helper 1)) '() ch)
  ) ;let
  (let* ((r (chan-recv! ch 5000 #f)) (args (task-result-error-args r)))
    (check (task-result-error-tag r) => 'unbound-variable)
    (check (string-contains? (car args) "rootlet-helper") => #t)
    (check (list-ref args 1) => 'rootlet-helper)
    (check (list-ref args 2) => 'procedure)
  ) ;let*
) ;let

(check-report)
