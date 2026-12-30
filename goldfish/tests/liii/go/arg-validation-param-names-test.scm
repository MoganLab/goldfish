;; (liii go) 实参预检形参名解析回归测试
;;
;; 实参预检此前仅按位置关联形参名，对 lambda* 的 keyword 参数与 rest 参数
;; 产生错误诊断：提交 (list :d proc) 会报告 "parameter b"（实为绑定到 d）；
;; rest 参数在第一个之后的位置丢失名称。本测试验证：
;;   - keyword 实参存在时省略形参名（位置绑定不确定）；
;;   - rest 参数的所有位置均报告 rest 形参名；
;;   - 普通 lambda 的位置形参名仍正确报告。
;;
;; 语法
;; ----
;; (spawn-task f args ch)
;; (task-result-recv! ch timeout-ms)
;;
;; 参数
;; ----
;; f : procedure
;; 在 worker 中执行的过程。
;; args : list
;; 传给 f 的参数列表（含 keyword 与 rest 实参）。
;; ch : channel
;; 结果 channel。
;; timeout-ms : integer
;; 接收结果的超时毫秒数。
;;
;; 返回值
;; ----
;; 无
;; 通过 check 验证结果并调用 check-report。

(import (scheme base) (liii go) (liii check) (liii string))

(check-set-mode! 'report-failed)

(define ch (make-chan 16))

;; 捕获预检抛出的 type-error 消息字符串
(define (preflight-message f args)
  (catch #t
    (lambda ()
      (spawn-task f args ch)
      ;; 正常投递成功时，收掉结果以免污染后续用例
      (task-result-recv! ch 10000)
      #f)
    (lambda (t a)
      (if (and (eq? t 'type-error) (pair? a) (string? (car a)))
        (car a)
        (symbol->string t)))))

;; 1. lambda* keyword 实参：提交 (list :d proc)，旧实现报告 "parameter b"，
;;    修复后应省略形参名。
(define* (f-kw a b (c 1) d) (list a b c d))
(define msg-kw (preflight-message f-kw (list :d (lambda (x) x))))
(check (string-contains msg-kw "parameter b") => #f)
(check (string-contains msg-kw "argument 2") => #t)

;; 2. rest 参数：第二个及之后的 rest 实参也应报告 rest 形参名。
(define (f-rest a b . rest) (list a b rest))
(define msg-rest2 (preflight-message f-rest (list 1 2 3 (lambda (x) x))))
(check (string-contains msg-rest2 "argument 4 (parameter rest)") => #t)

;; 3. rest 参数首个位置仍报告 rest 形参名。
(define msg-rest1 (preflight-message f-rest (list 1 2 (lambda (x) x))))
(check (string-contains msg-rest1 "argument 3 (parameter rest)") => #t)

;; 4. 普通 lambda 位置形参名仍正确报告。
(define (f-pos a b c) (list a b c))
(define msg-pos (preflight-message f-pos (list 1 2 (lambda (x) x))))
(check (string-contains msg-pos "argument 3 (parameter c)") => #t)

;; 5. s7 在未捕获时会用其余错误参数格式化含 ~ 的消息。
(let ((proc (lambda (x) x)))
  (catch #t
    (lambda ()
      (spawn-task (lambda (foo~) foo~) (list proc) ch)
      (check #f => #t)
    ) ;lambda
    (lambda (tag args)
      (check tag => 'type-error)
      (check (cdr args) => (list proc))
      (check (apply format #f args)
        => "spawn-task: argument 1 (parameter foo~) is not serializable (procedure): pass data explicitly or construct it on the worker"
      ) ;check
    ) ;lambda
  ) ;catch
) ;let

;; 6. 验证完整 args 列表未被 s7 破坏（无循环引用）且支持重新抛出 (re-raise)
(let ((proc (lambda (a) a)))
  (catch #t
    (lambda ()
      (catch #t
        (lambda ()
          (spawn-task (lambda (a) a) (list proc) ch)
          (check #f => #t)
        ) ;lambda
        (lambda (tag args)
          (check tag => 'type-error)
          (check (length args) => 2)
          (check (string? (car args)) => #t)
          (check (cadr args) => proc)
          ;; 重新抛出 (re-raise) 模式，例如 (liii par) 的 %par-rethrow!
          (apply error tag args)
        ) ;lambda
      ) ;catch
    ) ;lambda
    (lambda (re-tag re-args)
      (check re-tag => 'type-error)
      (check (length re-args) => 2)
      (check (string? (car re-args)) => #t)
      (check (cadr re-args) => proc)
    ) ;lambda
  ) ;catch
) ;let

(check-report)
