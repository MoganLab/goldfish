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
    (only (liii string) char-position string-replace)
    (liii syntax-case)
    (liii go internal channel)
    (only (liii go internal scheduler)
      %fiber-chan-send!
      %fiber-chan-recv!
      %fiber-chan-send-timeout!
      %fiber-chan-recv-timeout!
      %fiber-can-suspend?
      %ready-queue-empty?
      %fiber-select
    ) ;only
  ) ;import
  (export go go-worker-count make-chan chan? chan-send! chan-recv!
    chan-try-recv! chan-try-send! chan-close! chan-closed? select spawn-task
    spawn-task/source task-result-ok? task-result-error? task-result-value
    task-result-error-tag task-result-error-args task-result-recv!
  ) ;export
  (begin
    (define %go-spawn g_go-spawn)

    ;; worker 会话下是否应回退阻塞 C 原语：仅当不可协程级挂起
    ;; （worker idle-return 会话）且当前没有其它就绪 fiber 时才回退阻塞。
    ;; 存在同会话就绪 fiber 时仍走协程级挂起，让调度器切换运行它们，
    ;; 否则物理阻塞 worker 线程会卡住本可并发运行的同会话 fiber
    ;; （同会话 fiber 间 rendezvous 等场景）。
    (define (%chan-timeout-block?)
      (and (not (%fiber-can-suspend?)) (%ready-queue-empty?))
    ) ;define

    (define chan-send!
      (case-lambda
       ((ch val) (%fiber-chan-send! ch val))
       ((ch val timeout-ms)
        ;; 仅在调度器帧随挂起驻留的主会话，或存在同会话就绪 fiber 可并发
        ;; 调度时走协程级挂起；worker 会话且无其它就绪 fiber 时回退阻塞 C
        ;; 原语，否则挂起的 continuation 跨任务帧重放会提前触发 dynamic-wind
        ;; 收尾（#2036 引入的回归）。
        (if (%chan-timeout-block?)
          (g_chan-send! ch val timeout-ms)
          (%fiber-chan-send-timeout! ch val timeout-ms)
        ) ;if
       ) ;
      ) ;case-lambda
    ) ;define

    (define chan-recv!
      (case-lambda
       ((ch) (%fiber-chan-recv! ch))
       ((ch timeout-ms)
        (if (%chan-timeout-block?)
          (g_chan-recv! ch timeout-ms 'timeout)
          (%fiber-chan-recv-timeout! ch timeout-ms 'timeout)
        ) ;if
       ) ;
       ((ch timeout-ms default-val)
        (if (%chan-timeout-block?)
          (g_chan-recv! ch timeout-ms default-val)
          (%fiber-chan-recv-timeout! ch timeout-ms default-val)
        ) ;if
       ) ;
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

    ;; (go (fn arg ...)) 在后台 worker 线程的独立 s7 会话中执行函数调用。
    ;; 注意：捕获变量只支持可序列化的数据类型（数字、字符串、符号、列表、vector、
    ;; bytevector、channel、let 等），不支持过程/闭包——传入函数会在 spawn 时
    ;; 抛 type-error。在 body 中直接引用全局函数名（如 car、display）即可，无需捕获。
    ;; s7 内建引用（如 #_car、#_if）会被 GFValue 序列化器转换为对应符号，
    ;; 预检应放行这类引用；普通闭包、宏与 syntax 仍视为不可序列化。
    (define (%go-builtin-ref? val)
      (let ((s (object->string val)))
        (and (>= (string-length s) 2) (string=? (substring s 0 2) "#_"))
      ) ;let
    ) ;define

    (define (%go-transport-reason val)
      (cond
       ((and (or (procedure? val) (macro? val) (syntax? val)) (%go-builtin-ref? val))
        #f
       ) ;
       ((procedure? val) 'procedure)
       ((macro? val) 'macro)
       ((syntax? val) 'syntax)
       ((undefined? val) 'unbound)
       (else #f)
      ) ;cond
    ) ;define

    ;; 预检遍历节点预算上限，用于防止病态 DAG 共享与非 cdr 环的无限展开。
    (define %go-arg-check-budget 1000000)

    ;; s7 会把含 ~ 的错误消息当作格式串。转义字面量并用 ~* 跳过附带的实参值。
    (define (%go-error-param-name sym)
      (let ((name (symbol->string sym)))
        (if (char-position #\~ name)
          (string-append (string-replace name "~" "~~") "~*")
          name
        ) ;if
      ) ;let
    ) ;define

    (define (%go-check-arg-val val api index param-name budget-box ancestors)
      (let ((reason (%go-transport-reason val)))
        (when reason
          (let ((msg (if param-name
                       (string-append (symbol->string api)
                         ": argument "
                         (number->string index)
                         " (parameter "
                         (%go-error-param-name param-name)
                         ") is not serializable ("
                         (symbol->string reason)
                         "): pass data explicitly or construct it on the worker"
                       ) ;string-append
                       (string-append (symbol->string api)
                         ": argument "
                         (number->string index)
                         " is not serializable ("
                         (symbol->string reason)
                         "): pass data explicitly or construct it on the worker"
                       ) ;string-append
                     ) ;if
                ) ;msg
               ) ;
            (error 'type-error msg val)
          ) ;let
        ) ;when
      ) ;let
      (cond
       ((pair? val)
        (let loop
          ((curr val) (teleport val) (steps 0) (power 1))
          (cond ((not (pair? curr))
                 (unless (null? curr)
                   (%go-check-arg-val curr api index param-name budget-box ancestors)
                 ) ;unless
                ) ;
                ((and (> steps 0) (eq? curr teleport)) #t)
                (else
                  (let ((b (vector-ref budget-box 0)))
                    (if (<= b 0)
                      #t
                      (begin
                        (vector-set! budget-box 0 (- b 1))
                        (%go-check-arg-val (car curr) api index param-name budget-box ancestors)
                        (let ((next (cdr curr)))
                          (if (= steps power)
                            (loop next curr 0 (* power 2))
                            (loop next teleport (+ steps 1) power)
                          ) ;if
                        ) ;let
                      ) ;begin
                    ) ;if
                  ) ;let
                ) ;else
          ) ;cond
        ) ;let
       ) ;
       ;; bytevector 在 s7 同时满足 vector?，但其元素为不可变字节，
       ;; 不可能包含过程或其它不可序列化值，直接放行，避免逐字节递归验证
       ;; 1 MiB bytevector 带来的约 160ms 量级开销。
       ((bytevector? val) #f)
       ((vector? val)
        (if (memq val ancestors)
          #t
          (let ((b (vector-ref budget-box 0)))
            (if (<= b 0)
              #t
              (begin
                (vector-set! budget-box 0 (- b 1))
                (let ((new-ancestors (cons val ancestors)))
                  (if (= (length (vector-dimensions val)) 1)
                    ;; 一维向量直接按索引遍历元素，避免 vector->list 分配中间列表。
                    (let loop
                      ((i 0) (n (vector-length val)))
                      (when (< i n)
                        (%go-check-arg-val (vector-ref val i)
                          api
                          index
                          param-name
                          budget-box
                          new-ancestors
                        ) ;%go-check-arg-val
                        (loop (+ i 1) n)
                      ) ;when
                    ) ;let
                    ;; 多维向量的 vector-length 是总元素数，而单索引 vector-ref 沿第一维
                    ;; 取子向量（只到维度 0 长度为止），这里改用扁平化的 vector->list 遍历。
                    (for-each (lambda (x) (%go-check-arg-val x api index param-name budget-box new-ancestors))
                      (vector->list val)
                    ) ;for-each
                  ) ;if
                ) ;let
              ) ;begin
            ) ;if
          ) ;let
        ) ;if
       ) ;
      ) ;cond
    ) ;define

    (define (%go-args-have-keyword? args)
      (let loop
        ((as args))
        (cond ((not (pair? as)) #f)
              ((keyword? (car as)) #t)
              (else (loop (cdr as)))
        ) ;cond
      ) ;let
    ) ;define

    (define (%go-check-args args lambda-list api)
      (let* ((budget-box (vector %go-arg-check-budget))
             (info (if (null? lambda-list) (cons '() #f) (%go-binding-info lambda-list)))
             (fixed-names (car info))
             (rest-name (cdr info))
             ;; 当实参中包含 keyword 对象时，lambda* keyword 参数会重排位置绑定，
             ;; 无法按位置稳定关联形参名，统一省略名称避免错误诊断。
             (uncertain? (%go-args-have-keyword? args))
            ) ;
        (let loop
          ((as args) (ps fixed-names) (i 1))
          (when (pair? as)
            (let ((pname
                    (if uncertain? #f (cond ((pair? ps) (car ps)) (rest-name rest-name) (else #f)))
                  ) ;pname
                 ) ;
              (%go-check-arg-val (car as) api i pname budget-box '())
              (loop (cdr as) (if (pair? ps) (cdr ps) '()) (+ i 1))
            ) ;let
          ) ;when
        ) ;let
      ) ;let*
    ) ;define

    (define (%go-fire-and-forget fn . args)
      (if (not (procedure? fn))
        (error 'type-error "go: target must be a procedure" fn)
      ) ;if
      (let ((src (procedure-source fn)))
        (%go-check-args args
          (if (and (pair? src) (pair? (cdr src))) (cadr src) '())
          'go
        ) ;%go-check-args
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

    (define-syntax go
      (lambda (stx)
        (syntax-case stx
          ()
          ((_ (fn arg ...)) (syntax (%go-fire-and-forget fn arg ...)))
          (_ (error 'syntax-error
               "go: invalid syntax, expected (go (fn arg ...))"
               (syntax->datum stx)
             ) ;error
          ) ;_
        ) ;syntax-case
      ) ;lambda
    ) ;define-syntax

    ;; -----------------------------------------------------------------------
    ;; task-result-recv!：从任务结果 channel 接收并拆包。任务结束（含异常路径）
    ;; 后向 channel 送入恰好一个结果信封 (ok value) | (error tag args)，接收端
    ;; 不会因任务异常而永久死等。
    ;; -----------------------------------------------------------------------

    (define *task-result-timeout-sentinel* (cons #f #f))

    (define (%task-result-unwrap r)
      (cond
       ((and (pair? r) (eq? (car r) 'ok) (pair? (cdr r))) (cadr r))
       ((and (pair? r) (eq? (car r) 'error) (pair? (cdr r)))
        (apply error (cadr r) (caddr r))
       ) ;
       ((eof-object? r)
        (error 'value-error
          "task-result-recv!: channel closed without delivering a result"
          r
        ) ;error
       ) ;
       (else (error 'type-error "task-result-recv!: invalid result object" r))
      ) ;cond
    ) ;define

    (define task-result-recv!
      (case-lambda
       ((ch) (%task-result-unwrap (chan-recv! ch)))
       ((ch timeout-ms)
        (let ((r (chan-recv! ch timeout-ms *task-result-timeout-sentinel*)))
          (if (eq? r *task-result-timeout-sentinel*)
            (error 'timeout-error
              "task-result-recv!: timed out waiting for result"
              timeout-ms
            ) ;error
            (%task-result-unwrap r)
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

    ;; -----------------------------------------------------------------------
    ;; spawn-task / spawn-task/source：把 (apply f args) 投递到后台 worker，
    ;; 结果按任务结果协议送入调用方指定的 channel。f 的词法自由变量中的
    ;; 可序列化数据会自动捕获运输，无需显式列出。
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

    ;; 解析 lambda 源码参数列表的绑定信息，返回 (fixed-names . rest-name)。
    ;; fixed-names 是按位置绑定的形参名（含 lambda* 的 (name default) 取 name），
    ;; rest-name 是尾随 rest 形参名（如 (a b . rest) 中的 rest，或 (lambda args ...) 的 args），
    ;; 没有 rest 形参时为 #f。rest-name 仅在确为 dotted rest 时存在；
    ;; lambda* 的 keyword 参数属于位置/默认绑定，不计为 rest。
    (define (%go-binding-info args)
      (cond ((null? args) (cons '() #f))
            ((symbol? args) (cons '() args))
            ((pair? args)
             (let ((rest (%go-binding-info (cdr args))))
               (cons
                 (cons (if (pair? (car args)) (car (car args)) (car args)) (car rest))
                 (cdr rest)
               ) ;cons
             ) ;let
            ) ;
            (else (cons '() #f))
      ) ;cond
    ) ;define

    (define (%go-serializable-data? val)
      (and (not (undefined? val))
        (not (procedure? val))
        (not (syntax? val))
        (not (macro? val))
      ) ;and
    ) ;define

    ;; 提取 src 的词法自由变量：返回 (captured . dropped)。
    ;; captured 是 ((sym . val) ...) 可序列化绑定，会运输到 worker；
    ;; dropped 是 ((sym . reason) ...) 在 env 中可见但不可序列化而丢弃的变量。
    ;; 注意：env 可见的库函数（procedure）也会记入 dropped，但 worker 前导
    ;; import 或内建 rootlet 通常能正常解析；仅当 worker 报 unbound-variable 时才据此富化。
    (define (%go-free-vars src env)
      (if (not (pair? src))
        '(())
        (let* ((params (if (pair? (cdr src)) (%go-param-names (cadr src)) '()))
               (bindings '())
               (dropped '())
              ) ;
          (let walk
            ((x (cddr src)))
            (cond
             ((and (pair? x) (eq? (car x) 'quote)) #f)
             ((symbol? x)
              (when (and (not (memq x params)) (not (assq x bindings)) (not (assq x dropped)))
                (catch #t
                  (lambda ()
                    (let ((val (let-ref env x)))
                      (if (%go-serializable-data? val)
                        (set! bindings (cons (cons x val) bindings))
                        (let ((reason (%go-transport-reason val)))
                          (when (and reason (not (eq? reason 'unbound)))
                            (set! dropped (cons (cons x reason) dropped))
                          ) ;when
                        ) ;let
                      ) ;if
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
          (cons (reverse bindings) (reverse dropped))
        ) ;let*
      ) ;if
    ) ;define

    ;; 嵌入 worker 根环境执行。仅接受 src/s7_error.c 和 src/s7.c 中的完整
    ;; unbound-variable 模板及对应参数，避免覆盖带相同前缀的应用错误。
    (define %go-unbound-shape-code
      '(lambda (fmt sym rest)
         (case (length rest)
               ((0)
                (or (string=? fmt "unbound variable ~S")
                  (string=? fmt "unbound variable ~S (perhaps a stray comma?)")))
               ((1)
                (or (and (pair? (car rest))
                      (or (string=? fmt "unbound variable ~S in ~S")
                        (string=? fmt "'~S is unbound in ~S")))
                  (and (string=? fmt "unbound variable ~S, perhaps ~S?")
                    (symbol? (car rest)))
                  (and (string=? fmt
                         "unbound variable ~S, perhaps you meant (*s7* '~S)?")
                    (eq? sym (car rest)))))
               ((2)
                (or (and (string=? fmt "~S is unbound in (set! ~S ~S)")
                      (eq? sym (car rest)))
                  (and (pair? (car rest))
                    (or (and (string=? fmt
                               "unbound variable ~S in ~S, perhaps ~S?")
                          (symbol? (cadr rest)))
                      (and (string=? fmt
                             "unbound variable ~S in ~S, perhaps you meant (*s7* '~S)?")
                        (eq? sym (cadr rest)))))))
               ((3)
                (or (and (string=? fmt "'~S is unbound in ~S (~A[~D])")
                      (pair? (car rest))
                      (string? (cadr rest))
                      (integer? (caddr rest)))
                  (and (string=? fmt
                         "unbound variable ~S in (set! ~S ~S), perhaps you meant (*s7* '~S)?")
                    (eq? sym (car rest))
                    (eq? sym (caddr rest)))))
               (else #f)))
    ) ;define

    ;; 生成 worker 侧错误处理代码：unbound-variable 且符号在 worker 会话未定义时，
    ;; 若该符号在主会话存在但因不可序列化被丢弃，改写错误消息指明符号、原因与建议。
    ;; tag 保持 unbound-variable，信封仍为 (error tag args)。
    ;; 诊断逻辑放在 rootlet 环境中执行，不受捕获的同名用户绑定（如 rootlet、
    ;; assq、car）遮蔽：rootlet 本身可被 let 遮蔽，这里通过不可变绑定 *s7* 配合
    ;; 不可变语法 with-let 取根环境（with-let *s7* (rootlet)），序列化传输到 worker
    ;; 后仍是符号表达式而非捕获值。进入内层 catch 前先浅拷贝 args，避免 handler
    ;; 内再次抛异常时 s7 复用原 args 的 cons 链导致原始异常参数被覆写；
    ;; 整个富化过程再由 catch 兜底回退到原始 tag/args。
    (define (%go-worker-handler-code ch-sym drop-sym)
      (let ((enrich
              `((with-let (with-let *s7* (rootlet))
                  (lambda (tag args drop-list)
                    (let ((saved-args (map (lambda (x) x) args)))
                      (catch #t
                        (lambda ,()
                          (list 'error
                            tag
                            (let ((hit-sym (and (eq? tag 'unbound-variable)
                                             (pair? args)
                                             (string? (car args))
                                             (pair? (cdr args))
                                             (symbol? (cadr args))
                                             (,%go-unbound-shape-code
                                              (car args)
                                              (cadr args)
                                              (cddr args))
                                             (assq (cadr args) drop-list)
                                             (not (defined? (cadr args)
                                                    (rootlet)))
                                             (cadr args))))
                              (if hit-sym
                                (let ((reason (cdr (assq hit-sym drop-list)))
                                      (fmt "unbound variable ~A on worker: value on main session is not serializable (~A) and was not transported; construct or inline it in the task body, or import its library on the worker (only serializable data may be passed as arguments)~*"))
                                  ;; 普通名称保留原有纯文本消息；含 ~ 时交给 s7 格式化，~* 跳过原始 args。
                                  (list (if (char-position #\~
                                              (symbol->string hit-sym))
                                          fmt
                                          (format #f fmt hit-sym reason args))
                                    hit-sym
                                    reason
                                    args))
                                args))))
                        (lambda (t1 a1) (list 'error tag saved-args))))))
                tag
                args
                ,drop-sym)
            ) ;enrich
           ) ;
        `(catch #t
           (lambda ,() (chan-send! ,ch-sym ,enrich))
           (lambda (t2 a2)
             (catch #t
               (lambda ,() (chan-send! ,ch-sym (list 'error tag args)))
               (lambda (t3 a3)
                 (chan-send! ,ch-sym
                   (list 'error tag (list (object->string args))))))))
      ) ;let
    ) ;define

    ;; go-apply 与 go-apply/source 的共享投递逻辑：把 (src arg ...) 包装为
    ;; 带异常兜底的 worker 代码，连同捕获的自由变量一起 spawn。
    ;; worker 侧报 unbound-variable 且符号在 worker 会话未定义时，若该符号在主会话
    ;; 存在但因不可序列化被丢弃（dropped），改写错误消息指明原因；tag 保持
    ;; unbound-variable，信封仍为 (error tag args)。
    ;;
    ;; 为防止捕获的用户自由变量（如 list、chan-send!、catch、assq 等）遮蔽
    ;; worker 侧的信封构造与结果投递代码，%go-spawn 传入的 bindings 统一使用
    ;; gensym。用户的自由变量在独立的内层 let 中恢复，该内层 let 仅包裹目标
    ;; 过程调用本身；结果信封封装与 chan-send! 在用户绑定作用域外执行。
    (define (%go-ship-apply src env args ch)
      (let* ((libs (%go-active-libs))
             (free (%go-free-vars src env))
             (captured (car free))
             (dropped (cdr free))
             ;; 参数名与捕获变量名在 worker 侧统一用 gensym，避免与任何库符号或
             ;; 投递代码用到的名字冲突
             (arg-names (map (lambda (a) (gensym "go-arg")) args))
             (cap-gensyms (map (lambda (c) (gensym "go-cap")) captured))
             (ch-sym (gensym "spawn-task-ch"))
             (drop-sym (gensym "spawn-task-dropped"))
             (res-sym (gensym "spawn-task-res"))
             (names (append arg-names cap-gensyms (list ch-sym drop-sym)))
             (vals (append args (map cdr captured) (list ch dropped)))
             ;; 内层 let 仅把用户的原符号绑定为对应的 gensym 值，只包裹用户代码调用
             (user-bindings (map list (map car captured) cap-gensyms))
             (user-eval
               (if (null? user-bindings)
                 `(,src ,@arg-names)
                 `(let ,user-bindings (,src ,@arg-names))
               ) ;if
             ) ;user-eval
             (code
               `(catch #t
                  (lambda ,()
                    (begin
                      ,@(%go-worker-prelude libs)
                      (let ((,res-sym ,user-eval))
                        (chan-send! ,ch-sym (list 'ok ,res-sym)))))
                  (lambda (tag args) ,(%go-worker-handler-code ch-sym drop-sym)))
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
        (%go-check-args args (if (pair? (cdr src)) (cadr src) '()) 'spawn-task)
        (%go-ship-apply src (funclet f) args ch)
      ) ;let
    ) ;define

    ;; spawn-task/source：spawn-task 的源码级变体。src 是过程源码表达式（lambda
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
      (%go-check-args args
        (if (and (pair? src) (pair? (cdr src))) (cadr src) '())
        'spawn-task/source
      ) ;%go-check-args
      (%go-ship-apply src env args ch)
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
                              (%fiber-select (list (unsyntax-splicing (map cadr recv-cases)))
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
                              ) ;%fiber-select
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
