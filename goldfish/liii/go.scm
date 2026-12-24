;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

(define-library (liii go)
  (import (scheme base)
    (scheme case-lambda)
    (scheme time)
    (liii base)
    (liii error)
    (liii hash-table)
    (liii queue)
    (liii syntax-case)
    (liii go internal channel)
    (liii go internal scheduler)
  ) ;import
  (export go
    go-call
    go-apply
    go-apply/source
    go-worker-count
    go-active-worker-count
    go-result
    go-result-recv!
    make-chan
    chan?
    chan-send!
    chan-recv!
    chan-try-recv!
    chan-try-send!
    chan-close!
    chan-closed?
    select
    spawn-task
    spawn-task/source
    task-result-ok?
    task-result-error?
    task-result-value
    task-result-error-tag
    task-result-error-args
    task-result-recv!
    ;; worker 会话初始化钩子：C++ worker_loop 经 (liii go) 导入后调用。
    ;; 属内部接口，但为避免 C++ 重编译依赖暂保留于此（见 issue 1436）。
    %set-scheduler-idle-return!
    %run-worker-task
    %drain-suspended!
  ) ;export
  (begin
    (define %go-spawn g_go-spawn)

    (define chan-send!
      (case-lambda
       ((ch val) (%fiber-chan-send! ch val))
       ((ch val timeout-ms) (g_chan-send! ch val timeout-ms))
      ) ;case-lambda
    ) ;define

    (define chan-recv!
      (case-lambda
       ((ch) (%fiber-chan-recv! ch))
       ((ch timeout-ms) (g_chan-recv! ch timeout-ms))
       ((ch timeout-ms default-val) (g_chan-recv! ch timeout-ms default-val))
      ) ;case-lambda
    ) ;define

    (define chan-try-recv!
      (case-lambda
       ((ch) (g_chan-try-recv! ch #f))
       ((ch default-val) (g_chan-try-recv! ch default-val))
      ) ;case-lambda
    ) ;define

    (define (chan-try-send! ch val)
      (g_chan-send! ch val 0)
    ) ;define

    (define (go-worker-count)
      (g_go-worker-count)
    ) ;define

    (define (go-active-worker-count)
      (g_go-active-worker-count)
    ) ;define

    ;; 主会话当前已加载的 R7RS 库列表（用于构造 worker 代码的前导 import）
    (define (%go-active-libs)
      (catch #t
        (lambda ()
          (if (and (defined? '*r7rs-libraries*) (hash-table? *r7rs-libraries*))
            (map car *r7rs-libraries*)
            '()
          ) ;if
        ) ;lambda
        (lambda (t a) '())
      ) ;catch
    ) ;define

    ;; worker 代码前导：恢复 *load-path* 并 import 主会话的全部活动库
    (define (%go-worker-prelude libs)
      `((set! *load-path* ',*load-path*)
        ,@(if (null? libs) '() `((import ,@libs))))
    ) ;define

    (define (%go-arg-names n)
      (let loop
        ((i 0))
        (if (= i n)
          '()
          (cons (string->symbol (string-append "g_arg" (number->string i)))
            (loop (+ i 1))
          ) ;cons
        ) ;if
      ) ;let
    ) ;define

    ;; (go (captured-vars ...) body ...) 在后台 worker 线程的独立 s7 会话中执行 body。
    ;; 注意：捕获变量只支持可序列化的数据类型（数字、字符串、符号、列表、vector、
    ;; bytevector、channel、let 等），不支持过程/闭包——传入函数会在 spawn 时
    ;; 抛 type-error。在 body 中直接引用全局函数名（如 car、display）即可，无需捕获。
    (define (go-call fn . args)
      (if (not (procedure? fn))
        (error 'type-error "go: target must be a procedure" fn)
      ) ;if
      (let ((src (procedure-source fn)))
        (if (pair? src)
          (let* ((libs (%go-active-libs))
                 (arg-names (%go-arg-names (length args)))
                 (code
                   `(begin ,@(%go-worker-prelude libs) (,src ,@arg-names))
                 ) ;code
                ) ;
            (%go-spawn arg-names args code)
          ) ;let*
          (error 'type-error "go: cannot extract source code from procedure" fn)
        ) ;if
      ) ;let
    ) ;define

    (define %go-call go-call)

    (define-syntax go
      (lambda (stx)
        (syntax-case stx
          ()
          ((_ (fn arg ...)) (syntax (go-call fn arg ...)))
          (_ (error 'syntax-error
               "go: invalid syntax, expected (go (fn arg ...))"
               (syntax->datum stx)
             ) ;error
          ) ;_
        ) ;syntax-case
      ) ;lambda
    ) ;define-syntax

    ;; -----------------------------------------------------------------------
    ;; go-result：带结果回传的 go。worker 执行完毕（含异常路径）后把结果送入
    ;; 缓冲 1 的结果 channel，接收端不会因任务异常而永久死等。
    ;; 结果对象协议：(ok value) | (error tag args)
    ;; -----------------------------------------------------------------------

    (define *go-result-timeout-sentinel* (cons #f #f))

    (define (%go-result-unwrap r)
      (cond
       ((and (pair? r) (eq? (car r) 'ok) (pair? (cdr r))) (cadr r))
       ((and (pair? r) (eq? (car r) 'error) (pair? (cdr r)))
        (apply error (cadr r) (caddr r))
       ) ;
       (else (error 'type-error "go-result-recv!: invalid result object" r))
      ) ;cond
    ) ;define

    (define go-result-recv!
      (case-lambda
       ((ch) (%go-result-unwrap (chan-recv! ch)))
       ((ch timeout-ms)
        (let ((r (chan-recv! ch timeout-ms *go-result-timeout-sentinel*)))
          (if (eq? r *go-result-timeout-sentinel*)
            (error 'timeout-error
              "go-result-recv!: timed out waiting for result"
              timeout-ms
            ) ;error
            (%go-result-unwrap r)
          ) ;if
        ) ;let
       ) ;
      ) ;case-lambda
    ) ;define

    ;; -----------------------------------------------------------------------
    ;; 任务结果访问器：替代下游对 (ok value) / (error tag args) 裸 list 的
    ;; 手工拆包。信封底层形状不变，未来可无缝换成 record。
    ;; -----------------------------------------------------------------------

    (define (task-result-ok? r)
      (and (pair? r) (eq? (car r) 'ok) (pair? (cdr r)))
    ) ;define

    (define (task-result-error? r)
      (and (pair? r) (eq? (car r) 'error) (pair? (cdr r)))
    ) ;define

    (define (task-result-value r)
      (if (task-result-ok? r)
        (cadr r)
        (error 'type-error "task-result-value: not an ok result" r)
      ) ;if
    ) ;define

    (define (task-result-error-tag r)
      (if (task-result-error? r)
        (cadr r)
        (error 'type-error "task-result-error-tag: not an error result" r)
      ) ;if
    ) ;define

    (define (task-result-error-args r)
      (if (task-result-error? r)
        (caddr r)
        (error 'type-error "task-result-error-args: not an error result" r)
      ) ;if
    ) ;define

    ;; task-result-recv!：go-result-recv! 的新名称，语义不变。
    (define task-result-recv! go-result-recv!)

    ;; 内层 catch 覆盖"返回值/异常参数不可序列化"的失败：降级为 stderr 报告
    ;; （*go-err-handler* 只在 worker 会话中定义，此处引用不会出现在主会话）
    (define (%go-result-spawn vars vals body rc-sym rc)
      (let ((libs (%go-active-libs)))
        (%go-spawn (append vars (list rc-sym))
          (append vals (list rc))
          `(begin
             ,@(%go-worker-prelude libs)
             (catch #t
               (lambda ,() (chan-send! ,rc-sym (list 'ok (begin ,@body))))
               (lambda (tag args)
                 (catch #t
                   (lambda ,() (chan-send! ,rc-sym (list 'error tag args)))
                   (lambda (t2 a2) (*go-err-handler* t2 a2))))))
        ) ;%go-spawn
      ) ;let
    ) ;define

    (define-syntax go-result
      (lambda (stx)
        (syntax-case stx
          ()
          ((_ first . rest)
           (let* ((rc (car (generate-temporaries '(#f))))
                  (first-datum (syntax->datum (syntax first)))
                  (is-vars? (and (list? first-datum) (every symbol? first-datum) (pair? (syntax rest)))
                  ) ;is-vars?
                 ) ;
             (let ((real-vars (if is-vars? (syntax first) '()))
                   (real-body (if is-vars? (syntax rest) (syntax (first . rest))))
                  ) ;
               (quasisyntax
                 (let (((unsyntax rc) (make-chan 1)))
                   (%go-result-spawn '(unsyntax (syntax->datum real-vars))
                     (list (unsyntax-splicing (if is-vars? (syntax first) '())))
                     '(unsyntax (syntax->datum real-body))
                     '(unsyntax rc)
                     (unsyntax rc)
                   ) ;%go-result-spawn
                   (unsyntax rc)
                 ) ;let
               ) ;quasisyntax
             ) ;let
           ) ;let*
          ) ;
        ) ;syntax-case
      ) ;lambda
    ) ;define-syntax

    ;; -----------------------------------------------------------------------
    ;; go-apply：把 (apply f args) 投递到后台 worker，结果按 go-result 协议
    ;; 送入调用方指定的 channel。与 go/go-result 不同，f 的词法自由变量中
    ;; 的可序列化数据会自动捕获运输，无需显式列出。
    ;; -----------------------------------------------------------------------

    ;; 提取 lambda 源码参数列表中的参数名（默认参数 (name default) 取 name）
    (define (%go-param-names args)
      (cond ((null? args) '())
            ((symbol? args) (list args))
            ((pair? args)
             (let ((first (car args)))
               (cons (if (pair? first) (car first) first) (%go-param-names (cdr args)))
             ) ;let
            ) ;
            (else '())
      ) ;cond
    ) ;define

    (define (%go-serializable-data? val)
      (and (not (undefined? val))
        (not (procedure? val))
        (not (syntax? val))
        (not (macro? val))
      ) ;and
    ) ;define

    ;; 提取 src 的词法自由变量绑定：遍历源码中的符号，凡不是参数、
    ;; 尚未捕获且在 env 中已定义、值为可序列化数据的符号，都捕获运输。
    (define (%go-free-vars src env)
      (if (not (pair? src))
        '()
        (let* ((params (if (pair? (cdr src)) (%go-param-names (cadr src)) '()))
               (bindings '())
              ) ;
          (let walk
            ((x (cddr src)))
            (cond
             ((and (pair? x) (eq? (car x) 'quote)) #f)
             ((symbol? x)
              (when (and (not (memq x params)) (not (assq x bindings)))
                (catch #t
                  (lambda ()
                    (let ((val (let-ref env x)))
                      (when (%go-serializable-data? val)
                        (set! bindings (cons (cons x val) bindings))
                      ) ;when
                    ) ;let
                  ) ;lambda
                  (lambda (t a) #f)
                ) ;catch
              ) ;when
             ) ;
             ((pair? x) (walk (car x)) (walk (cdr x)))
             ((vector? x) (for-each walk (vector->list x)))
            ) ;cond
          ) ;let
          bindings
        ) ;let*
      ) ;if
    ) ;define

    ;; go-apply 与 go-apply/source 的共享投递逻辑：把 (src arg ...) 包装为
    ;; 带异常兜底的 worker 代码，连同捕获的自由变量一起 spawn。
    (define (%go-ship-apply src env args ch)
      (let* ((libs (%go-active-libs))
             (captured (%go-free-vars src env))
             ;; 参数名用 gensym，避免与用户捕获的自由变量重名
             (arg-names (map (lambda (a) (gensym "go-arg")) args))
             (ch-sym (gensym "go-apply-ch"))
             (names (append arg-names (map car captured) (list ch-sym)))
             (vals (append args (map cdr captured) (list ch)))
             (code
               `(catch #t
                  (lambda ,()
                    (begin
                      ,@(%go-worker-prelude libs)
                      (chan-send! ,ch-sym (list 'ok (,src ,@arg-names)))))
                  (lambda (tag args)
                    (catch #t
                      (lambda ,() (chan-send! ,ch-sym (list 'error tag args)))
                      (lambda (t2 a2)
                        (chan-send! ,ch-sym
                          (list 'error tag (list (object->string args))))))))
             ) ;code
            ) ;
        (%go-spawn names vals code)
      ) ;let*
    ) ;define

    (define (spawn-task f args ch)
      (unless (procedure? f)
        (type-error "spawn-task: first argument must be a procedure" f)
      ) ;unless
      (unless (list? args)
        (type-error "spawn-task: second argument must be a list" args)
      ) ;unless
      (unless (chan? ch)
        (type-error "spawn-task: third argument must be a channel" ch)
      ) ;unless
      (let ((src (procedure-source f)))
        (unless (pair? src)
          (type-error "spawn-task: cannot extract source code from procedure" f)
        ) ;unless
        (%go-ship-apply src (funclet f) args ch)
      ) ;let
    ) ;define

    ;; go-apply：旧名称，兼容包装。
    (define (go-apply f args ch)
      (spawn-task f args ch)
    ) ;define

    ;; go-apply/source：go-apply 的源码级变体。src 是过程源码表达式（lambda
    ;; 列表，或解析为过程的全局符号），env 是自由变量的捕获环境（通常是
    ;; 定义点的 funclet 或其派生 inlet）。供需要把多个过程的来源组合成一个
    ;; worker 的调用方（如 (liii par) 的分块 worker）使用，避免在主会话
    ;; eval 构造包装过程。
    (define (spawn-task/source src env args ch)
      (unless (or (pair? src) (symbol? src))
        (type-error "spawn-task/source: first argument must be a procedure source" src)
      ) ;unless
      (unless (let? env)
        (type-error "spawn-task/source: second argument must be an environment (let)"
          env
        ) ;type-error
      ) ;unless
      (unless (list? args)
        (type-error "spawn-task/source: third argument must be a list" args)
      ) ;unless
      (unless (chan? ch)
        (type-error "spawn-task/source: fourth argument must be a channel" ch)
      ) ;unless
      (%go-ship-apply src env args ch)
    ) ;define

    ;; go-apply/source：旧名称，兼容包装。
    (define (go-apply/source src env args ch)
      (spawn-task/source src env args ch)
    ) ;define

    (define-syntax select
      (lambda (stx)
        (syntax-case stx
          ()
          ((_ clause ...)
           (let ((else-branch #f)
                 (timeout-branch #f)
                 (timeout-arrow #f)
                 (timeout-ms 0)
                 (raw-clauses (syntax (clause ...)))
                 (cases '())
                ) ;
             (for-each
               (lambda (clause-stx)
                 (let ((clause (syntax->datum clause-stx)))
                   (cond
                    ((and (pair? clause) (eq? (car clause) 'else))
                     (if else-branch
                       (error 'syntax-error "select: multiple else clauses")
                       (set! else-branch (cdr clause-stx))
                     ) ;if
                    ) ;
                    ;; 形式 1: ((timeout ms) => proc) 或 ((timeout ms) body ...)
                    ((and (pair? clause) (pair? (car clause)) (eq? (caar clause) 'timeout))
                     (if (or timeout-branch timeout-arrow)
                       (error 'syntax-error "select: multiple timeout clauses")
                       (begin
                         (if
                           (or (null? (cdar clause)) (not (null? (cddar clause))))
                           (error 'syntax-error "select: invalid timeout clause format" clause)
                         ) ;if
                         (set! timeout-ms (cadar clause-stx))
                         (let ((rest (cdr clause-stx)))
                           (if
                             (and (pair? (syntax->datum rest)) (eq? (car (syntax->datum rest)) '=>))
                             (begin
                               (if
                                 (or (null? (cdr (syntax->datum rest)))
                                   (not (null? (cddr (syntax->datum rest))))
                                 ) ;or
                                 (error 'syntax-error "select: malformed => in timeout clause" clause)
                               ) ;if
                               (set! timeout-arrow (cadr rest))
                             ) ;begin
                             (set! timeout-branch rest)
                           ) ;if
                         ) ;let
                       ) ;begin
                     ) ;if
                    ) ;
                    ;; 形式 2: (timeout ms => proc) 或 (timeout ms body ...)
                    ((and (pair? clause) (eq? (car clause) 'timeout))
                     (if (or timeout-branch timeout-arrow)
                       (error 'syntax-error "select: multiple timeout clauses")
                       (begin
                         (if (null? (cdr clause))
                           (error 'syntax-error "select: invalid timeout clause format" clause)
                         ) ;if
                         (set! timeout-ms (cadr clause-stx))
                         (let ((rest (cddr clause-stx)))
                           (if
                             (and (pair? (syntax->datum rest)) (eq? (car (syntax->datum rest)) '=>))
                             (begin
                               (if
                                 (or (null? (cdr (syntax->datum rest)))
                                   (not (null? (cddr (syntax->datum rest))))
                                 ) ;or
                                 (error 'syntax-error "select: malformed => in timeout clause" clause)
                               ) ;if
                               (set! timeout-arrow (cadr rest))
                             ) ;begin
                             (set! timeout-branch rest)
                           ) ;if
                         ) ;let
                       ) ;begin
                     ) ;if
                    ) ;
                    ((and (pair? clause) (pair? (car clause))) (set! cases (cons clause-stx cases)))
                    (else (error 'syntax-error "select: invalid clause" clause))
                   ) ;cond
                 ) ;let
               ) ;lambda
               raw-clauses
             ) ;for-each

             (if (and else-branch (or timeout-branch timeout-arrow))
               (error 'syntax-error "select: cannot specify both else and timeout clauses")
             ) ;if

             (set! cases (reverse cases))

             (let ((result-sym (car (generate-temporaries '(#f))))
                   (t0-sym (car (generate-temporaries '(#f))))
                   (pre-bindings '())
                   (parsed-cases '())
                  ) ;
               (for-each
                 (lambda (c-stx)
                   (let* ((c (syntax->datum c-stx))
                          (action-stx (car c-stx))
                          (body-stx (cdr c-stx))
                          (action (car c))
                          (body (cdr c))
                          (op (car action))
                         ) ;
                     (cond
                      ((eq? op 'chan-recv!)
                       (let ((ch-sym (car (generate-temporaries '(#f)))))
                         (set! pre-bindings (cons (list ch-sym (cadr action-stx)) pre-bindings))
                         (if (and (pair? body) (eq? (car body) '=>))
                           (set! parsed-cases
                             (cons (list 'recv-arrow ch-sym (cadr body-stx)) parsed-cases)
                           ) ;set!
                           (set! parsed-cases
                             (cons (list 'recv ch-sym (caddr action-stx) body-stx) parsed-cases)
                           ) ;set!
                         ) ;if
                       ) ;let
                      ) ;
                      ((eq? op 'chan-send!)
                       (let ((ch-sym (car (generate-temporaries '(#f))))
                             (val-sym (car (generate-temporaries '(#f))))
                            ) ;
                         (set! pre-bindings
                           (cons (list ch-sym (cadr action-stx))
                             (cons (list val-sym (caddr action-stx)) pre-bindings)
                           ) ;cons
                         ) ;set!
                         (set! parsed-cases (cons (list 'send ch-sym val-sym body-stx) parsed-cases))
                       ) ;let
                      ) ;
                      (else (error 'syntax-error "select: unsupported channel operation" op))
                     ) ;cond
                   ) ;let*
                 ) ;lambda
                 cases
               ) ;for-each

               (set! pre-bindings (reverse pre-bindings))
               (set! parsed-cases (reverse parsed-cases))

               (let ((recv-cases '()) (send-cases '()))
                 (for-each
                   (lambda (c)
                     (if (or (eq? (car c) 'recv) (eq? (car c) 'recv-arrow))
                       (set! recv-cases (append recv-cases (list c)))
                       (set! send-cases (append send-cases (list c)))
                     ) ;if
                   ) ;lambda
                   parsed-cases
                 ) ;for-each

                 (let ((recv-dispatch
                         (let loop
                           ((rcs recv-cases) (i 0) (acc '()))
                           (if (null? rcs)
                             (reverse acc)
                             (let* ((rc (car rcs))
                                    (kind (car rc))
                                    (dispatch-expr
                                      (if (eq? kind 'recv-arrow)
                                        (quasisyntax ((unsyntax (caddr rc)) (vector-ref (unsyntax result-sym) 2)))
                                        (quasisyntax
                                         ((lambda ((unsyntax (caddr rc))) (unsyntax-splicing (cadddr rc)))
                                          (vector-ref (unsyntax result-sym) 2)
                                         ) ;
                                        ) ;quasisyntax
                                      ) ;if
                                    ) ;dispatch-expr
                                   ) ;
                               (loop (cdr rcs)
                                 (+ i 1)
                                 (cons
                                   (quasisyntax (((unsyntax i)) (unsyntax dispatch-expr)))
                                   acc
                                 ) ;cons
                               ) ;loop
                             ) ;let*
                           ) ;if
                         ) ;let
                       ) ;recv-dispatch
                       (send-dispatch
                         (let loop
                           ((scs send-cases) (i 0) (acc '()))
                           (if (null? scs)
                             (reverse acc)
                             (let ((dispatch-expr (quasisyntax (begin (unsyntax-splicing (cadddr (car scs)))))))
                               (loop (cdr scs)
                                 (+ i 1)
                                 (cons
                                   (quasisyntax (((unsyntax i)) (unsyntax dispatch-expr)))
                                   acc
                                 ) ;cons
                               ) ;loop
                             ) ;let
                           ) ;if
                         ) ;let
                       ) ;send-dispatch
                      ) ;
                   (quasisyntax
                     (let* ((unsyntax-splicing pre-bindings)
                            (unsyntax-splicing
                              (if timeout-arrow (list (list t0-sym (quasisyntax (current-jiffy)))) '())
                            ) ;unsyntax-splicing
                           ) ;
                       (let (((unsyntax result-sym)
                              (g_select (list (unsyntax-splicing (map cadr recv-cases)))
                                (list
                                  (unsyntax-splicing
                                    (map
                                      (lambda (c) (quasisyntax (cons (unsyntax (cadr c)) (unsyntax (caddr c)))))
                                      send-cases
                                    ) ;map
                                  ) ;unsyntax-splicing
                                ) ;list
                                (unsyntax (cond (else-branch 0)
                                                ((or timeout-branch timeout-arrow) timeout-ms)
                                                (else -1)
                                          ) ;cond
                                ) ;unsyntax
                              ) ;g_select
                             ) ;
                            ) ;
                         (if (not (unsyntax result-sym))
                           (unsyntax
                             (cond
                               (else-branch (quasisyntax (begin (unsyntax-splicing else-branch))))
                               (timeout-arrow
                                 (quasisyntax
                                   (let ((elapsed-ms
                                           (inexact->exact
                                             (round
                                               (* 1000.0 (/ (- (current-jiffy) (unsyntax t0-sym)) (jiffies-per-second)))
                                             ) ;round
                                           ) ;inexact->exact
                                         ) ;elapsed-ms
                                        ) ;
                                     ((unsyntax timeout-arrow) elapsed-ms)
                                   ) ;let
                                 ) ;quasisyntax
                               ) ;timeout-arrow
                               (timeout-branch (quasisyntax (begin (unsyntax-splicing timeout-branch))))
                               (else (quasisyntax (begin)))
                             ) ;cond
                           ) ;unsyntax
                           (case (vector-ref (unsyntax result-sym) 0)
                                 (unsyntax-splicing
                                   (if (pair? recv-cases)
                                     (list
                                       (quasisyntax
                                        ((0)
                                         (case (vector-ref (unsyntax result-sym) 1)
                                               (unsyntax-splicing recv-dispatch)
                                         ) ;case
                                        ) ;
                                       ) ;quasisyntax
                                     ) ;list
                                     '()
                                   ) ;if
                                 ) ;unsyntax-splicing
                                 (unsyntax-splicing
                                   (if (pair? send-cases)
                                     (list
                                       (quasisyntax
                                        ((1)
                                         (case (vector-ref (unsyntax result-sym) 1)
                                               (unsyntax-splicing send-dispatch)
                                         ) ;case
                                        ) ;
                                       ) ;quasisyntax
                                     ) ;list
                                     '()
                                   ) ;if
                                 ) ;unsyntax-splicing
                                 (else (error 'fatal-error "select: unreachable"))
                           ) ;case
                         ) ;if
                       ) ;let
                     ) ;let*
                   ) ;quasisyntax
                 ) ;let
               ) ;let
             ) ;let
           ) ;let
          ) ;
        ) ;syntax-case
      ) ;lambda
    ) ;define-syntax
  ) ;begin
) ;define-library
