;;
;; Copyright (C) 2024-2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
;; WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

(define-library (scheme base)
  (export let-values
    let*-values
    define-syntax
    syntax-rules
    syntax-error
    let-syntax
    letrec-syntax
    ;; R7RS 5: Program Structure
    define-values
    define-record-type
    ;; R7RS 6.1: Equivalence predicates
    eqv?
    eq?
    equal?
    ;; R7RS 6.2: Numbers
    ;; - 比较和算术
    =
    <
    >
    <=
    >=
    +
    -
    *
    /
    abs
    ;; - 数值函数
    square
    expt
    exact
    inexact
    max
    min
    floor
    floor/
    ceiling
    truncate
    truncate/
    truncate-quotient
    truncate-remainder
    round
    floor-quotient
    floor-remainder
    gcd
    lcm
    modulo
    quotient
    remainder
    numerator
    denominator
    rationalize
    exact-integer-sqrt
    number->string
    string->number
    ;; - 类型判断
    number?
    complex?
    real?
    rational?
    integer?
    exact?
    inexact?
    exact-integer?
    positive?
    negative?
    zero?
    odd?
    even?
    ;; R7RS 6.3: Booleans
    not
    boolean=?
    boolean?
    ;; R7RS 6.4: list
    pair?
    cons
    car
    cdr
    set-car!
    set-cdr!
    caar
    cadr
    cdar
    cddr
    null?
    list?
    make-list
    list
    length
    append
    reverse
    list-tail
    list-ref
    list-set!
    memq
    memv
    member
    assq
    assv
    assoc
    list-copy
    map
    for-each
    ;; R7RS 6.5: Symbol
    symbol?
    symbol=?
    string->symbol
    symbol->string
    ;; R7RS 6.6: Characters
    char?
    char=?
    char<?
    char>?
    char<=?
    char>=?
    char->integer
    integer->char
    ;; R7RS 6.7: String
    string?
    make-string
    string
    string-length
    string-ref
    string-set!
    string-copy
    string-append
    substring
    string-fill!
    string-copy!
    string->list
    list->string
    string=?
    string<?
    string>?
    string<=?
    string>=?
    ;; R7RS 6.8: Vector
    vector?
    make-vector
    vector
    vector-length
    vector-ref
    vector-set!
    vector->list
    list->vector
    vector->string
    string->vector
    vector-copy
    vector-copy!
    vector-fill!
    vector-append
    ;; R7RS 6.9: Bytevectors
    bytevector?
    make-bytevector
    bytevector
    bytevector-length
    bytevector-u8-ref
    bytevector-u8-set!
    bytevector-copy
    bytevector-copy!
    bytevector-append
    utf8->string
    string->utf8
    utf8-string-length
    bytevector-advance-utf8
    ;; Input and Output
    call-with-port
    input-port?
    output-port?
    port?
    binary-port?
    textual-port?
    port-open?
    input-port-open?
    output-port-open?
    current-input-port
    current-output-port
    current-error-port
    close-port
    close-input-port
    close-output-port
    open-input-string
    open-output-string
    get-output-string
    open-input-bytevector
    open-output-bytevector
    get-output-bytevector
    read-char
    peek-char
    read-line
    read-string
    read-u8
    peek-u8
    u8-ready?
    read-bytevector
    read-bytevector!
    write-char
    write-string
    write-u8
    write-bytevector
    newline
    flush-output-port
    eof-object?
    eof-object
    char-ready?
    ;; Control flow
    procedure?
    apply
    string-map
    vector-map
    string-for-each
    vector-for-each
    call-with-current-continuation
    call/cc
    values
    call-with-values
    dynamic-wind
    ;; Parameter objects
    make-parameter
    parameterize
    ;; Exception
    error
    error-object?
    error-object-message
    error-object-irritants
    with-exception-handler
    raise
    raise-continuable
    guard
    read-error?
    file-error?
  ) ;export
  (begin

    ;; R7RS 4.2.2: (let-values (<formals> <expr>) ...) 与
    ;; (let*-values (<formals> <expr>) ...) 把多值表达式的结果绑定到形参。
    ;;
    ;; 实现取自 SRFI-11 参考实现：
    ;;   Copyright (C) Lars Tansen (1999). All Rights Reserved.
    ;;   基于 Lars Tansen 编写、置于公共领域的 SRFI 11 参考实现。
    ;; 该版权头保留在 goldfish/srfi/srfi-11.scm 中；实现直接内联到
    ;; (scheme base)，避免 (scheme base) 反向依赖 (srfi srfi-11)。
    (define-syntax let-values
      (syntax-rules ()
        ((let-values () ?body0 ?body1 ...) ((lambda () ?body0 ?body1 ...)))

        ((let-values ((?formals ?expr))
           ?body0
           ?body1
           ...
         ) ;let-values
         (call-with-values (lambda () ?expr) (lambda ?formals ?body0 ?body1 ...))
        ) ;

        ((let-values (?binding0 ?binding1 ?binding2 ...)
           ?body0
           ?body1
           ...
         ) ;let-values
         (let-values "eval"
           (?binding0 ?binding1 ?binding2 ...)
           ()
           ()
           (begin
             ?body0
             ?body1
             ...
           ) ;begin
         ) ;let-values
        ) ;

        ((let-values "eval"
           ()
           (?formal ...)
           (?t ...)
           ?body
         ) ;let-values
         (let-values "apply"
           (?formal ...)
           (?t ...)
           ?body
         ) ;let-values
        ) ;

        ((let-values "eval"
           ((?f ?e) . ?more)
           (?formal ...)
           (?t ...)
           ?body
         ) ;let-values
         (call-with-values (lambda () ?e)
           (lambda t (let-values "eval" ?more (?formal ... ?f) (?t ... t) ?body))
         ) ;call-with-values
        ) ;

        ((let-values "apply" () () ?body) ?body)

        ((let-values "apply"
           (?f . ?f-more)
           (?t . ?t-more)
           ?body
         ) ;let-values
         (apply (lambda ?f (let-values "apply" ?f-more ?t-more ?body)) ?t)
        ) ;
      ) ;syntax-rules
    ) ;define-syntax

    (define-syntax let*-values
      (syntax-rules ()
        ((let*-values () ?body0 ?body1 ...) ((lambda () ?body0 ?body1 ...)))

        ((let*-values (?binding0 ?binding1 ...)
           ?body0
           ?body1
           ...
         ) ;let*-values
         (let-values (?binding0)
           (let*-values (?binding1 ...)
             ?body0
             ?body1
             ...
           ) ;let*-values
         ) ;let-values
        ) ;
      ) ;syntax-rules
    ) ;define-syntax

    ;; R7RS 6.4: (list? obj) 仅当 obj 是有限完全列表时返回 #t
    ;; 点对结尾（improper list）和循环列表都不是有限完全列表，返回 #f
    (define list? proper-list?)

    (define-macro (define-values vars expression)

      `(if (not (null? ',vars))
         (varlet (curlet) ((lambda ,vars (curlet)) ,expression)))
    ) ;define-macro

    (define exact inexact->exact)

    (define inexact exact->inexact)

    (define (max2 x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "max: parameter must be real number")
      ) ;when
      (if (or (inexact? x) (inexact? y)) (inexact (s7-max x y)) (s7-max x y))
    ) ;define

    (define (max x . xs)
      (let loop
        ((current-max x) (remaining xs))
        (if (null? remaining)
          current-max
          (loop (max2 current-max (car remaining)) (cdr remaining))
        ) ;if
      ) ;let
    ) ;define

    (define (min2 x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "min: parameter must be real number")
      ) ;when
      (if (or (inexact? x) (inexact? y)) (inexact (s7-min x y)) (s7-min x y))
    ) ;define

    (define (min x . xs)
      (let loop
        ((current-min x) (remaining xs))
        (if (null? remaining)
          current-min
          (loop (min2 current-min (car remaining)) (cdr remaining))
        ) ;if
      ) ;let
    ) ;define

    (define (floor x)
      (if (inexact? x) (if (eqv? x -0.0) -0.0 (inexact (s7-floor x))) (s7-floor x))
    ) ;define

    (define (ceiling x)
      (if (inexact? x)
        (if (eqv? x -0.0) -0.0 (inexact (s7-ceiling x)))
        (s7-ceiling x)
      ) ;if
    ) ;define

    (define (truncate x)
      (if (inexact? x)
        (if (eqv? x -0.0) -0.0 (inexact (s7-truncate x)))
        (s7-truncate x)
      ) ;if
    ) ;define

    (define (round x)
      (if (inexact? x)
        (if (or (= x -0.5) (eqv? x -0.0)) -0.0 (inexact (s7-round x)))
        (s7-round x)
      ) ;if
    ) ;define

    (define (floor-quotient x y)
      (floor (/ x y))
    ) ;define

    (define (floor/ x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "floor/: parameters must be real numbers")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "floor/: division by zero")
      ) ;when
      (let ((q (floor (/ x y))) (r (modulo x y)))
        (values q r)
      ) ;let
    ) ;define

    (define (floor-remainder x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "floor-remainder: parameters must be reals")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "floor-remainder: division by zero")
      ) ;when
      (modulo x y)
    ) ;define

    (define (truncate/ x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "truncate/: parameters must be real numbers")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "truncate/: division by zero")
      ) ;when
      (let* ((q (truncate (/ x y))) (r (- x (* q y))))
        (values q r)
      ) ;let*
    ) ;define

    (define (truncate-quotient x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "truncate-quotient: parameters must be real numbers")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "truncate-quotient: division by zero")
      ) ;when
      (truncate (/ x y))
    ) ;define

    (define (truncate-remainder x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "truncate-remainder: parameters must be reals")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "truncate-remainder: division by zero")
      ) ;when
      (let* ((q (truncate (/ x y))) (r (- x (* q y))))
        r
      ) ;let*
    ) ;define

    (define (modulo x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "modulo: parameters must be reals")
      ) ;when
      (when (zero? y)
        (error 'division-by-zero "modulo: division by zero")
      ) ;when
      (s7-modulo x y)
    ) ;define

    (define (lcm2 x y)
      (when (or (not (real? x)) (not (real? y)))
        (error 'type-error "lcm: parameters must be reals")
      ) ;when
      (cond
       ((and (inexact? x) (exact? y)) (inexact (s7-lcm (exact x) y)))
       ((and (exact? x) (inexact? y)) (inexact (s7-lcm x (exact y))))
       ((and (inexact? x) (inexact? y)) (inexact (s7-lcm (exact x) (exact y))))
       (else (s7-lcm x y))
      ) ;cond
    ) ;define

    (define (lcm . args)
      (cond ((null? args) 1)
            ((null? (cdr args)) (lcm2 (car args) 1))
            ((null? (cddr args)) (lcm2 (car args) (cadr args)))
            (else
              (apply lcm (cons (lcm (car args) (cadr args)) (cddr args)))
            ) ;else
      ) ;cond
    ) ;define

    (define (square x)
      (* x x)
    ) ;define

    (define (exact-integer-sqrt n)
      (when (not (exact-integer? n))
        (error 'type-error "n must be an exact non-negative integer" n)
      ) ;when
      (when (< n 0)
        (error 'value-error "n must be non-negative" n)
      ) ;when
      (let* ((a (sqrt n)) (b (inexact->exact (floor a))) (square-b (square b)))
        (if (= square-b n) (values b 0) (values b (- n square-b)))
      ) ;let*
    ) ;define

    (define (numerator q)
      (if (inexact? q) (inexact (s7-numerator (exact q))) (s7-numerator q))
    ) ;define

    (define (denominator q)
      (if (inexact? q) (inexact (s7-denominator (exact q))) (s7-denominator q))
    ) ;define

    ;; R7RS 6.2.6：rationalize 的精确性遵循“传染”规则——任一参与运算的参数
    ;; 为非精确实数时结果必须非精确；全部参数精确时结果精确。s7 的 C 内建
    ;; g_rationalize 总是返回精确有理数/整数，故在此包装：保留其 1 参 / 2 参
    ;; arity 与错误行为，仅在精确性上修正。
    ;; 单参形式 (rationalize x)：仅 x 一个参数参与运算，x 精确则结果精确，
    ;; x 非精确则结果非精确（隐式 within 由 s7 提供，不改变这一判定）。
    (define %s7-rationalize rationalize)

    (define (rationalize x . rest)
      (let ((r (apply %s7-rationalize x rest)))
        (if
          (and (exact? x) (or (null? rest) (exact? (car rest))))
          r
          (inexact r)
        ) ;if
      ) ;let
    ) ;define

    (define (rational? obj)
      (and (real? obj) (< obj +inf.0) (> obj -inf.0))
    ) ;define

    (define (integer? obj)
      (and (rational? obj)
        (if (inexact? obj)
          (or (>= (abs obj) 9007199254740992.0) (= obj (floor obj)))
          (= obj (floor obj))
        ) ;if
      ) ;and
    ) ;define

    ;; R7RS 6.2.6: exact-integer? 要求精确且为整数。
    ;; 不能直接用 integer? 别名，否则 3.0 这类非精确整数会被误判为精确整数。
    (define (exact-integer? obj)
      (and (integer? obj) (exact? obj))
    ) ;define

    (define (boolean=? obj1 obj2 . rest)
      (define (same-boolean obj rest)
        (if (null? rest) #t (and (equal? obj (car rest)) (same-boolean obj (cdr rest))))
      ) ;define
      (cond ((not (boolean? obj1)) #f)
            ((not (boolean? obj2)) #f)
            ((not (equal? obj1 obj2)) #f)
            (else (same-boolean obj1 rest))
      ) ;cond
    ) ;define

    (define (symbol=? sym1 sym2 . rest)
      (define (same-symbol sym rest)
        (if (null? rest) #t (and (eq? sym (car rest)) (same-symbol sym (cdr rest))))
      ) ;define
      (cond ((not (symbol? sym1)) #f)
            ((not (symbol? sym2)) #f)
            ((not (eq? sym1 sym2)) #f)
            (else (same-symbol sym1 rest))
      ) ;cond
    ) ;define

    (define bytevector byte-vector)

    (define bytevector? byte-vector?)

    (define make-bytevector make-byte-vector)

    (define bytevector-length length)

    (define bytevector-u8-ref byte-vector-ref)

    (define bytevector-u8-set! byte-vector-set!)

    (define*
      (bytevector-copy v (start 0) (end (and (bytevector? v) (bytevector-length v))))
      (unless (bytevector? v)
        (error 'type-error "bytevector-copy: parameter must be a bytevector" v)
      ) ;unless
      (unless (and (exact-integer? start) (exact-integer? end))
        (error 'type-error "bytevector-copy: start and end must be integers")
      ) ;unless
      (if (or (< start 0) (> start end) (> end (bytevector-length v)))
        (error 'out-of-range "bytevector-copy")
      ) ;if
      (let ((new-v (make-bytevector (- end start))))
        (let loop
          ((i start) (j 0))
          (if (>= i end)
            new-v
            (begin
              (bytevector-u8-set! new-v j (bytevector-u8-ref v i))
              (loop (+ i 1) (+ j 1))
            ) ;begin
          ) ;if
        ) ;let
      ) ;let
    ) ;define*

    ;; R7RS 6.9：(bytevector-copy! to at from [start [end]]) 把 from 的
    ;; [start, end) 区间复制到 to 的 at 起始位置。源与目标重叠时按
    ;; “先拷入临时字节向量再拷入目标”的语义处理。
    (define*
      (bytevector-copy! to
        at
        from
        (start 0)
        (end (and (bytevector? from) (bytevector-length from)))
      ) ;bytevector-copy!
      (unless (bytevector? to)
        (error 'type-error "bytevector-copy!: 'to' must be a bytevector" to)
      ) ;unless
      (unless (exact-integer? at)
        (error 'type-error "bytevector-copy!: 'at' must be an integer" at)
      ) ;unless
      (unless (bytevector? from)
        (error 'type-error "bytevector-copy!: 'from' must be a bytevector" from)
      ) ;unless
      (unless (and (exact-integer? start) (exact-integer? end))
        (error 'type-error "bytevector-copy!: 'start' and 'end' must be integers")
      ) ;unless
      (if
        (or (< at 0)
          (> at (bytevector-length to))
          (< start 0)
          (> start (bytevector-length from))
          (< end 0)
          (> end (bytevector-length from))
          (> start end)
          (> (+ at (- end start)) (bytevector-length to))
        ) ;or
        (error 'out-of-range "bytevector-copy!")
        ;; 先拷到临时字节向量，再写入目标，天然满足重叠语义
        (let ((tmp (bytevector-copy from start end)))
          (let loop
            ((to-i at) (from-i 0))
            (if (>= from-i (bytevector-length tmp))
              to
              (begin
                (bytevector-u8-set! to to-i (bytevector-u8-ref tmp from-i))
                (loop (+ to-i 1) (+ from-i 1))
              ) ;begin
            ) ;if
          ) ;let
        ) ;let
      ) ;if
    ) ;define*

    (define (bytevector-append . args)
      (for-each (lambda (bv)
                  (unless (bytevector? bv)
                    (error 'type-error "bytevector-append: argument must be a bytevector" bv)
                  ) ;unless
                ) ;lambda
        args
      ) ;for-each
      (apply append args)
    ) ;define

    (define* (bytevector-advance-utf8 bv index (end (length bv)))
      (if (>= index end)
        index
        (let ((byte (bv index)))
          (cond
            ;; 1-byte sequence (0xxxxxxx)
            ((< byte 128) (+ index 1))

            ;; 2-byte sequence (110xxxxx 10xxxxxx)
            ((< byte 224)
             (if (>= (+ index 1) end)
               index
               (let ((next-byte (bv (+ index 1))))
                 (if (not (= (logand next-byte 192) 128)) index (+ index 2))
               ) ;let
             ) ;if
            ) ;

            ;; 3-byte sequence (1110xxxx 10xxxxxx 10xxxxxx)
            ((< byte 240)
             (if (>= (+ index 2) end)
               index
               (let ((next-byte1 (bv (+ index 1))) (next-byte2 (bv (+ index 2))))
                 (if
                   (or (not (= (logand next-byte1 192) 128)) (not (= (logand next-byte2 192) 128)))
                   index
                   (+ index 3)
                 ) ;if
               ) ;let
             ) ;if
            ) ;

            ;; 4-byte sequence (11110xxx 10xxxxxx 10xxxxxx 10xxxxxx)
            ((< byte 248)
             (if (>= (+ index 3) end)
               index
               (let ((next-byte1 (bv (+ index 1)))
                     (next-byte2 (bv (+ index 2)))
                     (next-byte3 (bv (+ index 3)))
                    ) ;
                 (if
                   (or (not (= (logand next-byte1 192) 128))
                     (not (= (logand next-byte2 192) 128))
                     (not (= (logand next-byte3 192) 128))
                   ) ;or
                   index
                   (+ index 4)
                 ) ;if
               ) ;let
             ) ;if
            ) ;
            (else index)
          ) ;cond
        ) ;let
      ) ;if
    ) ;define*

    (define (utf8-string-length str)
      (let ((bv (string->byte-vector str)) (N (string-length str)))
        (if (zero? N)
          0
          (let loop
            ((pos 0) (cnt 0))
            (let ((next-pos (bytevector-advance-utf8 bv pos N)))
              (cond ((= next-pos N) (+ cnt 1))
                    ((= next-pos pos) (error 'value-error "Invalid UTF-8 sequence at index: " pos))
                    (else (loop next-pos (+ cnt 1)))
              ) ;cond
            ) ;let
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define* (utf8->string bv (start 0) (end (bytevector-length bv)))
      (if (or (< start 0) (> end (bytevector-length bv)) (> start end))
        (error 'out-of-range start end)
        (let loop
          ((pos start))
          (let ((next-pos (bytevector-advance-utf8 bv pos end)))
            (cond
             ((= next-pos end) (copy bv (make-string (- end start)) start end))
             ((= next-pos pos) (error 'value-error "Invalid UTF-8 sequence at index: " pos))
             (else (loop next-pos))
            ) ;cond
          ) ;let
        ) ;let
      ) ;if
    ) ;define*

    (define* (string->utf8 str (start 0) (end #t)) (g_string->utf8 str start end))

    ;; guard 的卫生基础设施（Issue 1341）。
    ;;
    ;; 旧 define-macro 实现的展开产物里含裸的 cond/else/apply/throw，会被使用点
    ;; 同名局部绑定遮蔽（如 (guard (cond ...) ...) 直接崩溃）。本层把 guard 的
    ;; 全部运行时机制封装进以下闭包：自由标识符在本库定义环境中解析，
    ;; 对使用点遮蔽免疫；宏展开产物只嵌入对这些闭包的过程对象引用，
    ;; 不携带任何裸的特殊形式或过程名。
    ;;
    ;; 异常协议：body 正常 → 值原样透传（含多值）；异常 → 打包为
    ;; (list %guard-tag args)，作为唯一返回值与正常路径区分。
    ;;
    ;; guard 与 R7RS raise/raise-continuable 的协作：
    ;; R7RS 的 raise/raise-continuable 通过当前异常处理器（current-exception-handler
    ;; 参数）分发，而非 s7 原生 throw/catch。若 guard 仅靠 catch #t，则嵌套在
    ;; with-exception-handler 内的 guard 会漏掉 raise——raise 直接交给外层 self
    ;; 处理器，绕过 guard。故 guard 在执行 body 期间临时把 current-exception-handler
    ;; 替换为 %guard-raise-handler：它把条件以 %guard-raise-tag 重新 throw 进
    ;; guard 自己的 catch，使 guard 能优先于外层处理器捕获 raise/raise-continuable。
    ;; 当 guard 无匹配子句需 re-raise 时，对来自 raise 的条件，应把原始条件交回
    ;; guard 激活前的那个 current-exception-handler（orig-handler），由它在原动态
    ;; 环境中处理；对 s7 原生 throw（error/file-error/read-error 等），仍按原样
    ;; (apply throw ...) 重新抛出。

    (define %guard-tag (list 'guard 'tag))

    ;; 专用于“经 raise/raise-continuable 进入 guard”的 throw 标签。
    ;; 必须是非 pair 对象（vector）：%guard-try 的 catch handler 会对 pair? 的
    ;; 参数做 list-copy 以防 s7 复用/改写参数结构，pair 标签会被拷贝而丢失 eq?
    ;; 同一性；vector 不被拷贝，标签在 throw → catch → reraise 全链路保持 eq?。
    ;; throw 载荷为：条件值 obj、guard 激活前的 current-exception-handler。
    (define %guard-raise-tag (vector 'guard 'raise 'tag))

    (define %file-error-tags
      '(file file-error io-error file-not-found-error permission-denied-error)
    ) ;define

    (define %read-error-tags '(read read-error string-read-error read-incomplete))

    ;; 执行 body：异常时打包标记。S7 会复用/改写 catch handler 的参数列表，
    ;; 且内层 payload 列表与异常结构共享（跨求值步骤会被改写为循环结构），
    ;; 故逐层拷贝两层结构。
    ;; 在 body 执行期间，将 current-exception-handler 直接换为 %guard-raise-handler，
    ;; 使 raise/raise-continuable 以 %guard-raise-tag 进入本 catch，优先于外层
    ;; with-exception-handler 被捕获；其余 s7 原生 throw（error 等）照常被
    ;; catch #t 捕获。
    ;; 这里不使用 parameterize/dynamic-wind：s7 的 throw 在穿越 dynamic-wind 展开
    ;; 时会改写 throw 参数（如把 payload 覆盖为 %parameter-exchange），导致 catch
    ;; handler 拿不到原始 payload。手动换入/换出避免了该问题，且 body 内部的
    ;; 嵌套 parameterize 仍会基于当前值正确动态作用。catch handler 中恢复
    ;; 原值；正常返回路径同样恢复。
    (define (%guard-try body-thunk)
      (let ((orig-handler (current-exception-handler)))
        (catch #t
          (lambda ()
            (dynamic-wind (lambda () (current-exception-handler (%guard-raise-handler orig-handler)))
              body-thunk
              (lambda () (current-exception-handler orig-handler))
            ) ;dynamic-wind
          ) ;lambda
          (lambda args
            (list %guard-tag
              (map (lambda (x) (if (pair? x) (list-copy x) x)) (list-copy args))
            ) ;list
          ) ;lambda
        ) ;catch
      ) ;let
    ) ;define

    ;; guard 在 body 期间安装的异常处理器：把 raise/raise-continuable 的条件
    ;; 以 %guard-raise-tag 重新 throw 进 guard 的 catch。
    ;; raise-continuable 传给处理器的是 (cons %continuable-tag obj) 信封（供
    ;; with-exception-handler 的 self 区分可继续性）；guard 的语义是“逃逸型”
    ;; 处理器（子句匹配后以子句值作为 guard 的返回值跳出，不恢复到 raise 的
    ;; 调用点），故这里解包信封、直接把原始条件交给子句链；后续 re-raise 也
    ;; 按非 continuable 语义把原始条件交回 orig-handler。
    (define (%guard-raise-handler orig-handler)
      (lambda (obj)
        (throw %guard-raise-tag
          (if (and (pair? obj) (eq? (car obj) %continuable-tag)) (cdr obj) obj)
          orig-handler
        ) ;throw
      ) ;lambda
    ) ;define

    ;; 消费 %guard-try 结果：正常 → 原样透传；打包值 → 交 dispatch 分发，
    ;; 其返回值为 guard 表达式的值；dispatch 未匹配时应重新抛出原异常。
    (define (%guard-run body-thunk dispatch)
      (call-with-values (lambda () (%guard-try body-thunk))
        (lambda vals
          (if (and (pair? vals)
                (null? (cdr vals))
                (pair? (car vals))
                (eq? (caar vals) %guard-tag)
              ) ;and
            (dispatch (cadr (car vals)))
            (apply values vals)
          ) ;if
        ) ;lambda
      ) ;call-with-values
    ) ;define

    ;; 从打包的异常参数中提取条件值：caught-args 形如 (tag payload-list ...)。
    ;; 0. 若 tag 为 %guard-raise-tag（条件来自 R7RS raise/raise-continuable），
    ;;    payload-list 为 (obj orig-handler)，条件即 obj（%guard-raise-handler
    ;;    已解包 raise-continuable 的信封，子句链拿到的是原始条件）。
    ;; 1. 若首个 payload 是 R7RS <error-object>，直接交付该错误对象。
    ;; 2. 若 tag 为 'no-catch（由 R7RS 标准 (error "m" ...) 产生），转译为 kind 为 'user 的标准 <error-object>。
    ;; 3. 若 tag 为文件错误相关符号，转译为相应 kind 的 <error-object>。
    ;; 4. 若 tag 为读取错误相关符号，转译为 kind 为 'read-error 的 <error-object>。
    ;; 5. 其余情况原样提取首个 payload，兼容底层与既有测试。
    (define (%guard-condition caught-args)
      (cond ((eq? (car caught-args) %guard-raise-tag) (car (cadr caught-args)))
            ((and (pair? caught-args) (pair? (cdr caught-args)) (pair? (cadr caught-args)))
             (let ((tag (car caught-args)) (payload (car (cadr caught-args))))
               (cond ((error-object? payload) payload)
                     ((and (eq? tag 'no-catch) (string? payload))
                      (%make-error-object 'user payload (list-copy (cdr (cadr caught-args))))
                     ) ;
                     ((memq tag %file-error-tags)
                      (%make-error-object tag
                        (catch #t
                          (lambda () (apply format #f (cadr caught-args)))
                          (lambda _ (if (string? payload) payload (object->string payload)))
                        ) ;catch
                        (list-copy (cdr (cadr caught-args)))
                      ) ;%make-error-object
                     ) ;
                     ((memq tag %read-error-tags)
                      (%make-error-object 'read-error
                        (if (string? payload) payload (object->string payload))
                        (list-copy (cdr (cadr caught-args)))
                      ) ;%make-error-object
                     ) ;
                     (else payload)
               ) ;cond
             ) ;let
            ) ;
            (else (if (pair? caught-args) (car caught-args) caught-args))
      ) ;cond
    ) ;define

    ;; 恢复并重新抛出打包的异常参数（re-raise 语义）。
    ;; caught-args 形如 (tag payload-list ...)。
    ;; 1. 若 tag 为 %guard-raise-tag（条件来自 R7RS raise/raise-continuable），
    ;;    payload-list 为 (obj orig-handler)。把原始条件 obj 交回 guard 激活前的
    ;;    current-exception-handler（orig-handler），使其在原动态环境中被处理
    ;;    （外层 with-exception-handler 的 self 仍会按 R7RS 语义执行用户 handler
    ;;    并在非 continuable 返回时报 “exception handler returned”）；
    ;;    若 orig-handler 为默认处理器，则按默认策略重新 throw。
    ;;    orig-handler 正常返回（非逃逸）时按 R7RS 报 “exception handler returned”。
    ;; 2. 其余 s7 原生 throw（error/file-error/read-error 等）按原样
    ;;    (apply throw tag payload ...) 重新抛出。
    (define (%guard-reraise caught-args)
      (if (eq? (car caught-args) %guard-raise-tag)
        (let* ((info (cadr caught-args)) (obj (car info)) (orig-handler (cadr info)))
          (orig-handler obj)
          ;; orig-handler 正常返回（非逃逸）意味着 re-raise 后处理器未跳转，
          ;; 按 R7RS 语义报错。
          (error "exception handler returned")
        ) ;let*
        (apply throw (car caught-args) (cadr caught-args))
      ) ;if
    ) ;define

    ;; 按序驱动子句链：clauses 是扁平列表 (test1 handler1 test2 handler2 ...)，
    ;; test 是 (lambda (var) ...)，var 为条件值；test 求值 #f 则链下一子句；
    ;; test 非假时把 test 值与异常参数一并传给 handler（=> 子句用 test 值，
    ;; 普通子句忽略）；链尾 reraise。
    ;; 全部控制流（if/apply/throw）在本闭包内，免疫使用点遮蔽。
    (define (%guard-dispatch caught-args clauses)
      (if (null? clauses)
        (%guard-reraise caught-args)
        (let ((t ((car clauses) (%guard-condition caught-args))))
          (if t
           ((cadr clauses) caught-args t)
           (%guard-dispatch caught-args (cddr clauses))
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define-macro (guard results . body)
      (unless (and (pair? results) (symbol? (car results)))
        (error 'syntax-error "guard: malformed results specification" results)
      ) ;unless
      (let* ((var (car results))
             (clauses (cdr results))
             (dispatcher %guard-dispatch)
             (runner %guard-run)
            ) ;
        ;; 每个子句编译为 (test-lambda handler-lambda) 两元素，全部子句拼成
        ;; 扁平列表 (list t1 h1 t2 h2 ...)。特殊形式（=> / else）在编译期
        ;; 归一化：else → 测试恒真；=> → handler 内调用 receiver。
        ;; 闭包体内只引用宏改名的 var 与用户表达式，控制流全部交给 dispatcher。
        (define (compile-one-clause clause)
          (cond
           ((eq? (car clause) 'else)
            (list
              `(lambda (,var) #t)
              `(lambda (caught-args t)
                 ((lambda (,var) ,@(cdr clause))
                  (,%guard-condition caught-args)))
            ) ;list
           ) ;
           ((and (pair? (cdr clause)) (eq? (cadr clause) '=>))
            (list
              `(lambda (,var) ,(car clause))
              `(lambda (caught-args t)
                 ((lambda (,var) (,(caddr clause) t))
                  (,%guard-condition caught-args)))
            ) ;list
           ) ;
           (else
             (list
               `(lambda (,var) ,(car clause))
               `(lambda (caught-args t)
                  ((lambda (,var)
                     ,@(if (null? (cdr clause))
                         (list 't)
                         `((begin ,@(cdr clause)))))
                   (,%guard-condition caught-args)))
             ) ;list
           ) ;else
          ) ;cond
        ) ;define
        (define (compile-clauses cls)
          (if (null? cls) ''() `(list ,@(apply append
                                          (map compile-one-clause cls))))
        ) ;define
        `(,runner
          (lambda ,() ,@body)
          (lambda (caught-args)
            (,dispatcher caught-args ,(compile-clauses clauses))))
      ) ;let*
    ) ;define-macro

    ;; R7RS 的 error 直接引用底层 s7 原生原语对象（而非 Scheme lambda 包装）。
    ;; s7 的 g_error 天然是 R7RS 签名的超集：
    ;;   首参 string? → 以 'no-catch 抛出（R7RS 规范路径）
    ;;   首参 symbol? → 以该符号为 tag 抛出（s7 显式类型路径）
    ;; 用 lambda 包装会遮蔽 C 原语，在大对象场景（如 srfi-113 set-size 百万元素）
    ;; 引发段错误；直接别名则与原生行为完全一致。
    ;; R7RS 语义补全（error-object 构造）由 %guard-condition 桥接层完成：
    ;; guard 捕获 'no-catch 信封时即时转译为标准 <error-object>。
    (define error ((rootlet) 'error))

    (define (read-error? obj)
      (cond
       ((error-object? obj) (and (memq (%error-object-kind obj) %read-error-tags) #t))
       ((and (pair? obj) (memq (car obj) %read-error-tags)) #t)
       (else #f)
      ) ;cond
    ) ;define

    ;; R7RS 4.2.2 参数对象：参数对象是过程，零参调用返回当前值。
    ;;
    ;; (make-parameter init converter?) 依 R7RS-small：converter 存在时
    ;; 必须是单参过程，init 与后续写入的新值都先经 converter 转换。
    ;; SRFI-39 语义兼容：一参调用 (param obj) 直接修改参数值（同样过
    ;; converter）。
    ;;
    ;; 内部协议（仅供 parameterize 使用）：
    ;;   (param v '%parameter-convert)   → (convert v)，不写入：预先转换新值
    ;;   (param v '%parameter-exchange)  → 原子换入 v（不再经 converter），
    ;;                                     返回旧值：parameterize 进入/退出
    ;;                                     各调一次即恢复，旧值不做二次转换
    (define* (make-parameter init (converter #f))
      (let* ((convert (or converter (lambda (x) x))) (value (convert init)))
        (lambda args
          (cond ((null? args) value)
                ((null? (cdr args)) (set! value (convert (car args))))
                ((and (null? (cddr args)) (eq? (cadr args) '%parameter-convert))
                 (convert (car args))
                ) ;
                ((and (null? (cddr args)) (eq? (cadr args) '%parameter-exchange))
                 (let ((old value))
                   (set! value (car args))
                   old
                 ) ;let
                ) ;
                (else (error 'wrong-number-of-args "make-parameter: invalid arguments"))
          ) ;cond
        ) ;lambda
      ) ;let*
    ) ;define*

    ;; R7RS 4.2.2 (parameterize ((param value) ...) body ...)：动态作用域内
    ;; 临时替换参数值，退出时恢复。基于 dynamic-wind，展开为卫生的
    ;; syntax-rules（取代 s7 原版 define-macro 实现，免疫使用点遮蔽）。
    ;;
    ;; 语义要点：
    ;; 1. 先求值全部 param/value 表达式并逐个经 converter 转换，
    ;;    转换失败时外层绑定不受影响；
    ;; 2. 全部新值就绪后才替换任何参数（后面的 value 看到的是旧值）；
    ;; 3. 进入/退出各执行一次 exchange：写入已转换的新值、取回旧值，
    ;;    旧值不经 converter 二次转换，call/cc 重入时行为仍正确。
    (define-syntax parameterize
      (syntax-rules ()
        ((parameterize () body ...) (let () body ...))
        ((parameterize ((param value) ...)
           body
           ...
         ) ;parameterize
         (let ((parameters (list param ...)) (inputs (list value ...)))
           (let ((bindings (map (lambda (p v) (p v '%parameter-convert)) parameters inputs)))
             (let ((exchange
                     (lambda ()
                       (set! bindings
                         (map (lambda (p v) (p v '%parameter-exchange)) parameters bindings)
                       ) ;set!
                     ) ;lambda
                   ) ;exchange
                  ) ;
               (dynamic-wind exchange (lambda () body ...) exchange)
             ) ;let
           ) ;let
         ) ;let
        ) ;
      ) ;syntax-rules
    ) ;define-syntax

    (define (file-error? obj)
      (cond
       ((error-object? obj) (and (memq (%error-object-kind obj) %file-error-tags) #t))
       ((and (pair? obj) (memq (car obj) %file-error-tags)) #t)
       (else #f)
      ) ;cond
    ) ;define

    ;; R7RS 6.11 Exceptions: with-exception-handler, raise, raise-continuable
    (define %default-exception-handler
      (lambda (exn)
        (if (error-object? exn)
          (apply throw
            (%error-object-kind exn)
            (cons (error-object-message exn) (error-object-irritants exn))
          ) ;apply
          (apply throw #t (list exn))
        ) ;if
      ) ;lambda
    ) ;define

    (define current-exception-handler (make-parameter %default-exception-handler))

    (define %continuable-tag (list 'continuable 'tag))

    (define (raise-continuable obj)
     ((current-exception-handler) (cons %continuable-tag obj))
    ) ;define

    (define (raise obj)
     ((current-exception-handler) obj)
     (error "exception handler returned")
    ) ;define

    (define (with-exception-handler handler thunk)
      (letrec ((orig-handler (current-exception-handler))
               (self
                 (lambda (exn)
                   (parameterize ((current-exception-handler orig-handler))
                     (cond
                      ((and (pair? exn) (eq? (car exn) %continuable-tag)) (handler (cdr exn)))
                      (else (handler exn) (error "exception handler returned"))
                     ) ;cond
                   ) ;parameterize
                 ) ;lambda
               ) ;self
              ) ;
        (parameterize ((current-exception-handler self))
          (thunk)
        ) ;parameterize
      ) ;letrec
    ) ;define

    (define (call-with-port port proc)
      (let ((res (proc port)))
        (if res (close-port port))
        res
      ) ;let
    ) ;define

    (define (port? p)
      (or (input-port? p) (output-port? p))
    ) ;define

    ;; textual-port? / binary-port? 由 C 层原语提供（rootlet），
    ;; 这里不再定义同名别名，端口必须恰为 textual 或 binary 之一（R7RS 6.13.1）。

    ;; [1263] port-open? 判断端口是否打开（R7RS 6.13.1）
    (define (port-open? p)
      (not (port-closed? p))
    ) ;define

    (define (input-port-open? p)
      (not (port-closed? p))
    ) ;define

    (define (output-port-open? p)
      (not (port-closed? p))
    ) ;define

    (define (close-port p)
      (if (input-port? p) (close-input-port p) (close-output-port p))
    ) ;define

    (define (open-input-bytevector bv)
      (unless (bytevector? bv)
        (error 'type-error "open-input-bytevector: argument must be a bytevector" bv)
      ) ;unless
      (mark-port-binary! (open-input-string (byte-vector->string bv)))
    ) ;define

    (define (open-output-bytevector)
      (mark-port-binary! (open-output-string))
    ) ;define

    (define %s7-get-output-string get-output-string)
    (define %s7-read-char read-char)
    (define %s7-peek-char peek-char)
    (define %s7-read-line read-line)
    (define %s7-read-string read-string)
    (define %s7-char-ready? char-ready?)
    (define %s7-write-char write-char)
    (define %s7-write-string write-string)
    (define %s7-newline newline)

    ;; R7RS 6.10 map/for-each：s7 原生实现对「多列表且其一为循环列表」的场景
    ;; 遍历长度不正确（早停），且对循环列表 (length ls) 返回 +inf.0。
    ;; 此处仅在检测到循环列表参数时改按「最小有限长度」迭代修正，
    ;; 其余情况（含 vector/string 等序列参数）完全委托 s7 原生原语，
    ;; 以保留 s7 的既有行为与多态扩展。
    (define %s7-map map)
    (define %s7-for-each for-each)

    (define (%lists-have-cycle? lists)
      ;; 单次遍历完成：列表骨架检查 + 循环检测。
      ;; 返回 #t：全部为列表骨架且至少一个为循环列表；
      ;; 返回 #f：全部为列表骨架但无循环；
      ;; 返回 'delegate：存在非列表骨架参数（vector/string 等），
      ;;   应委托 s7 原生原语以保留其多态扩展。
      (let loop
        ((rest lists))
        (cond ((null? rest) #f)
              ((or (pair? (car rest)) (null? (car rest)))
               (if (infinite? (length (car rest))) #t (loop (cdr rest)))
              ) ;
              (else 'delegate)
        ) ;cond
      ) ;let
    ) ;define

    (define (%min-finite-length lists)
      ;; 仅在已确认含循环列表时调用：循环列表长度 +inf.0，取最小有限长度。
      (let loop
        ((rest (cdr lists)) (n (length (car lists))))
        (cond ((null? rest) n)
              ((< (length (car rest)) n) (loop (cdr rest) (length (car rest))))
              (else (loop (cdr rest) n))
        ) ;cond
      ) ;let
    ) ;define

    (define (map proc . lists)
      ;; 单列表快速通道：委托 s7 原生原语。单循环列表时原生与修正路径
      ;; 均无限迭代，行为等价，故无需进入检测流程。
      (if (or (null? lists) (null? (cdr lists)))
        (apply %s7-map proc lists)
        (case (%lists-have-cycle? lists)
              ((#t)
               (let ((n (%min-finite-length lists)))
                 (let loop
                   ((i 0) (rests lists) (acc '()))
                   (if (>= i n)
                     (reverse acc)
                     (loop (+ i 1) (%s7-map cdr rests) (cons (apply proc (%s7-map car rests)) acc))
                   ) ;if
                 ) ;let
               ) ;let
              ) ;
              (else (apply %s7-map proc lists))
        ) ;case
      ) ;if
    ) ;define

    (define (for-each proc . lists)
      ;; 单列表快速通道：见 map 说明。
      (if (or (null? lists) (null? (cdr lists)))
        (apply %s7-for-each proc lists)
        (case (%lists-have-cycle? lists)
              ((#t)
               (let ((n (%min-finite-length lists)))
                 (let loop
                   ((i 0) (rests lists))
                   (if (>= i n)
                     (if #f #f)
                     (begin
                       (apply proc (%s7-map car rests))
                       (loop (+ i 1) (%s7-map cdr rests))
                     ) ;begin
                   ) ;if
                 ) ;let
               ) ;let
              ) ;
              (else (apply %s7-for-each proc lists))
        ) ;case
      ) ;if
    ) ;define

    ;; R7RS 6.13.1 Ports: 端口类型的防御性隔离检查
    ;; 文本端口与二进制端口必须隔离，对文本端口执行二进制操作或对二进制端口执行文本操作均属于错误。

    (define (get-output-string port)
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "get-output-string: expected an open output port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "get-output-string: expected a textual port" port)
      ) ;unless
      (%s7-get-output-string port)
    ) ;define

    (define (get-output-bytevector port)
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "get-output-bytevector: expected an open output port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "get-output-bytevector: expected a binary port" port)
      ) ;unless
      (string->byte-vector (%s7-get-output-string port))
    ) ;define

    (define* (read-u8 (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-u8: expected an open input port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "read-u8: expected a binary port" port)
      ) ;unless
      (read-byte port)
    ) ;define*

    (define* (peek-u8 (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "peek-u8: expected an open input port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "peek-u8: expected a binary port" port)
      ) ;unless
      (let ((c (%s7-peek-char port)))
        (if (eof-object? c) c (char->integer c))
      ) ;let
    ) ;define*

    (define* (u8-ready? (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "u8-ready?: expected an open input port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "u8-ready?: expected a binary port" port)
      ) ;unless
      (%s7-char-ready? port)
    ) ;define*

    (define*
      (read-bytevector! bytevector
        (port (current-input-port))
        (start 0)
        (end (and (bytevector? bytevector) (bytevector-length bytevector)))
      ) ;read-bytevector!
      (unless (bytevector? bytevector)
        (error 'type-error
          "read-bytevector!: first argument must be a bytevector"
          bytevector
        ) ;error
      ) ;unless
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-bytevector!: expected an open input port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "read-bytevector!: expected a binary port" port)
      ) ;unless
      (unless (and (exact-integer? start) (exact-integer? end))
        (error 'type-error "read-bytevector!: start and end must be integers")
      ) ;unless
      (if (or (< start 0) (< end start) (> end (bytevector-length bytevector)))
        (error 'out-of-range "read-bytevector!")
        (if (= start end)
          0
          (let loop
            ((i start))
            (if (>= i end)
              (- end start)
              (let ((b (read-byte port)))
                (if (eof-object? b)
                  (if (= i start) b (- i start))
                  (begin
                    (bytevector-u8-set! bytevector i b)
                    (loop (+ i 1))
                  ) ;begin
                ) ;if
              ) ;let
            ) ;if
          ) ;let
        ) ;if
      ) ;if
    ) ;define*

    (define* (read-bytevector k (port (current-input-port)))
      (unless (and (exact-integer? k) (>= k 0))
        (error 'type-error "read-bytevector: k must be a non-negative integer" k)
      ) ;unless
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-bytevector: expected an open input port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "read-bytevector: expected a binary port" port)
      ) ;unless
      (if (= k 0)
        (make-bytevector 0)
        (let* ((bv (make-bytevector k)) (n (read-bytevector! bv port 0 k)))
          (cond ((eof-object? n) n)
                ((= n k) bv)
                (else (bytevector-copy bv 0 n))
          ) ;cond
        ) ;let*
      ) ;if
    ) ;define*

    (define* (write-u8 byte (port (current-output-port)))
      (unless (and (exact-integer? byte) (<= 0 byte 255))
        (error 'type-error "write-u8: expected a byte (exact integer in 0..255)" byte)
      ) ;unless
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "write-u8: expected an open output port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "write-u8: expected a binary port" port)
      ) ;unless
      (write-byte byte port)
    ) ;define*

    ;; 文本输入: read-char, peek-char, read-line, read-string, char-ready?
    (define* (read-char (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-char: expected an open input port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "read-char: expected a textual port" port)
      ) ;unless
      (%s7-read-char port)
    ) ;define*

    (define* (peek-char (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "peek-char: expected an open input port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "peek-char: expected a textual port" port)
      ) ;unless
      (%s7-peek-char port)
    ) ;define*

    (define* (read-line (port (current-input-port)) (with-eol #f))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-line: expected an open input port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "read-line: expected a textual port" port)
      ) ;unless
      (%s7-read-line port with-eol)
    ) ;define*

    (define* (read-string k (port (current-input-port)))
      (unless (and (exact-integer? k) (>= k 0))
        (error 'type-error "read-string: k must be a non-negative integer" k)
      ) ;unless
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "read-string: expected an open input port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "read-string: expected a textual port" port)
      ) ;unless
      (%s7-read-string k port)
    ) ;define*

    (define* (char-ready? (port (current-input-port)))
      (unless (and (input-port? port) (input-port-open? port))
        (error 'type-error "char-ready?: expected an open input port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "char-ready?: expected a textual port" port)
      ) ;unless
      (%s7-char-ready? port)
    ) ;define*

    ;; 文本输出: write-char, write-string, newline
    (define* (write-char char (port (current-output-port)))
      (unless (char? char)
        (error 'type-error "write-char: first argument must be a character" char)
      ) ;unless
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "write-char: expected an open output port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "write-char: expected a textual port" port)
      ) ;unless
      (%s7-write-char char port)
    ) ;define*

    (define (write-string string . rest)
      (unless (string? string)
        (error 'type-error "write-string: first argument must be a string" string)
      ) ;unless
      (let ((port (if (null? rest) (current-output-port) (car rest)))
            (start
              (if (or (null? rest) (null? (cdr rest))) 0 (cadr rest))
            ) ;start
            (end
              (if (or (null? rest) (null? (cdr rest)) (null? (cddr rest)))
                (string-length string)
                (caddr rest)
              ) ;if
            ) ;end
           ) ;
        (unless (and (output-port? port) (output-port-open? port))
          (error 'type-error "write-string: expected an open output port" port)
        ) ;unless
        (unless (textual-port? port)
          (error 'type-error "write-string: expected a textual port" port)
        ) ;unless
        (unless (and (exact-integer? start) (<= 0 start))
          (error 'type-error "write-string: start must be a non-negative integer" start)
        ) ;unless
        (unless (and (exact-integer? end) (<= start end (string-length string)))
          (error 'out-of-range
            "write-string: invalid start or end index"
            (list start end)
          ) ;error
        ) ;unless
        (%s7-write-string string port start end)
      ) ;let
    ) ;define

    (define* (newline (port (current-output-port)))
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "newline: expected an open output port" port)
      ) ;unless
      (unless (textual-port? port)
        (error 'type-error "newline: expected a textual port" port)
      ) ;unless
      (%s7-newline port)
    ) ;define*

    (define*
      (write-bytevector bytevector
        (port (current-output-port))
        (start 0)
        (end (and (bytevector? bytevector) (bytevector-length bytevector)))
      ) ;write-bytevector
      (unless (bytevector? bytevector)
        (error 'type-error
          "write-bytevector: first argument must be a bytevector"
          bytevector
        ) ;error
      ) ;unless
      (unless (and (output-port? port) (output-port-open? port))
        (error 'type-error "write-bytevector: expected an open output port" port)
      ) ;unless
      (unless (binary-port? port)
        (error 'type-error "write-bytevector: expected a binary port" port)
      ) ;unless
      (unless (and (exact-integer? start) (exact-integer? end))
        (error 'type-error "write-bytevector: start and end must be integers")
      ) ;unless
      (if (or (< start 0) (< end start) (> end (bytevector-length bytevector)))
        (error 'out-of-range "write-bytevector")
        (let loop
          ((i start))
          (if (< i end)
            (begin
              (write-byte (bytevector-u8-ref bytevector i) port)
              (loop (+ i 1))
            ) ;begin
            (values)
          ) ;if
        ) ;let
      ) ;if
    ) ;define*

    (define (eof-object)
      #<eof>
    ) ;define

    (define list-copy copy)

    (define (string-copy str . start_end)
      (cond ((null? start_end) (substring str 0))
            ((= (length start_end) 1) (substring str (car start_end)))
            ((= (length start_end) 2) (substring str (car start_end) (cadr start_end)))
            (else (error 'wrong-number-of-args))
      ) ;cond
    ) ;define

    (define (string-map p . args)
      (apply string (apply map p args))
    ) ;define

    (define string-for-each for-each)

    (define*
      (vector-copy v (start 0) (end (and (vector? v) (vector-length v))))
      (if (not (vector? v))
        (error 'type-error "vector-copy: parameter must be a vector")
        (if (or (not (exact-integer? start)) (not (exact-integer? end)))
          (error 'type-error "vector-copy: start and end must be integers")
          (if (or (< start 0) (> start end) (> end (vector-length v)))
            (error 'out-of-range "vector-copy")
            (let ((new-v (make-vector (- end start))))
              (let loop
                ((i start) (j 0))
                (if (>= i end)
                  new-v
                  (begin
                    (vector-set! new-v j (vector-ref v i))
                    (loop (+ i 1) (+ j 1))
                  ) ;begin
                ) ;if
              ) ;let
            ) ;let
          ) ;if
        ) ;if
      ) ;if
    ) ;define*

    (define (vector-map p . args)
      (if (not (procedure? p))
        (error 'type-error "vector-map: first parameter must be a procedure")
      ) ;if
      (if (null? args)
        (error 'wrong-number-of-args "vector-map: requires at least one vector")
      ) ;if
      (for-each
        (lambda (v)
          (if (not (vector? v))
            (error 'type-error "vector-map: parameter must be a vector")
          ) ;if
        ) ;lambda
        args
      ) ;for-each
      (apply vector (apply map p args))
    ) ;define

    (define (vector-for-each p . args)
      (if (not (procedure? p))
        (error 'type-error "vector-for-each: first parameter must be a procedure")
      ) ;if
      (if (null? args)
        (error 'wrong-number-of-args "vector-for-each: requires at least one vector")
      ) ;if
      (for-each
        (lambda (v)
          (if (not (vector? v))
            (error 'type-error "vector-for-each: parameter must be a vector")
          ) ;if
        ) ;lambda
        args
      ) ;for-each
      (apply for-each p args)
    ) ;define

    (define (vector-fill! vec fill . rest)
      (unless (vector? vec)
        (error 'type-error "vector-fill!: first argument must be a vector" vec)
      ) ;unless
      (unless (null? rest)
        (unless (exact-integer? (car rest))
          (error 'type-error "vector-fill!: start must be an integer" (car rest))
        ) ;unless
        (unless (null? (cdr rest))
          (unless (exact-integer? (cadr rest))
            (error 'type-error "vector-fill!: end must be an integer" (cadr rest))
          ) ;unless
        ) ;unless
      ) ;unless
      (apply fill! vec fill rest)
    ) ;define

    (define*
      (vector-copy! to
        at
        from
        (start 0)
        (end (and (vector? from) (vector-length from)))
      ) ;vector-copy!
      (if (not (vector? to))
        (error 'type-error "vector-copy!: 'to' must be a vector")
        (if (not (exact-integer? at))
          (error 'type-error "vector-copy!: 'at' must be an integer")
          (if (not (vector? from))
            (error 'type-error "vector-copy!: 'from' must be a vector")
            (if (or (not (exact-integer? start)) (not (exact-integer? end)))
              (error 'type-error "vector-copy!: 'start' and 'end' must be integers")
              (if
                (or (< at 0)
                  (< start 0)
                  (> start (vector-length from))
                  (< end 0)
                  (> end (vector-length from))
                  (> start end)
                  (> (+ at (- end start)) (vector-length to))
                ) ;or
                (error 'out-of-range "vector-copy!")
                ;; 先拷到临时向量，再写入目标，天然满足重叠语义
                (let ((tmp (vector-copy from start end)))
                  (let loop
                    ((to-i at) (from-i 0))
                    (if (>= from-i (vector-length tmp))
                      to
                      (begin
                        (vector-set! to to-i (vector-ref tmp from-i))
                        (loop (+ to-i 1) (+ from-i 1))
                      ) ;begin
                    ) ;if
                  ) ;let
                ) ;let
              ) ;if
            ) ;if
          ) ;if
        ) ;if
      ) ;if
    ) ;define*

    ;; R7RS 6.7：(string-copy! to at from [start [end]]) 把 from 的
    ;; [start, end) 区间复制到 to 的 at 起始位置。源与目标重叠时按
    ;; “先拷入临时串再拷入目标”的语义处理。
    (define*
      (string-copy! to
        at
        from
        (start 0)
        (end (and (string? from) (string-length from)))
      ) ;string-copy!
      (if (not (string? to))
        (error 'type-error "string-copy!: 'to' must be a string")
        (if (not (exact-integer? at))
          (error 'type-error "string-copy!: 'at' must be an integer")
          (if (not (string? from))
            (error 'type-error "string-copy!: 'from' must be a string")
            (if (or (not (exact-integer? start)) (not (exact-integer? end)))
              (error 'type-error "string-copy!: 'start' and 'end' must be integers")
              (if
                (or (< at 0)
                  (> at (string-length to))
                  (< start 0)
                  (> start (string-length from))
                  (< end 0)
                  (> end (string-length from))
                  (> start end)
                  (> (+ at (- end start)) (string-length to))
                ) ;or
                (error 'out-of-range "string-copy!")
                ;; 先拷到临时串，再写入目标，天然满足重叠语义
                (let ((tmp (substring from start end)))
                  (let loop
                    ((to-i at) (from-i 0))
                    (if (>= from-i (string-length tmp))
                      to
                      (begin
                        (string-set! to to-i (string-ref tmp from-i))
                        (loop (+ to-i 1) (+ from-i 1))
                      ) ;begin
                    ) ;if
                  ) ;let
                ) ;let
              ) ;if
            ) ;if
          ) ;if
        ) ;if
      ) ;if
    ) ;define*

    ;; 0-clause BSD
    ;; Bill Schottstaedt
    ;; from S7 source repo: r7rs.scm
    (define* (vector->string v (start 0) (end #f))
      (if (null? v)
        ""
        (if (not (vector? v))
          (error 'type-error "vector->string: first argument must be a vector")
          (let ((stop (or end (vector-length v))))
            (if (or (not (exact-integer? start)) (not (exact-integer? stop)))
              (error 'type-error "vector->string: start and end must be integers")
              (if (or (< start 0) (> start stop) (> stop (vector-length v)))
                (error 'out-of-range "vector->string: index out of range")
                (let ((s (make-string (- stop start))))
                  (let loop
                    ((i start) (j 0))
                    (if (>= i stop)
                      s
                      (let ((c (vector-ref v i)))
                        (if (not (char? c))
                          (error 'type-error "vector->string: elements must be characters")
                          (begin
                            (string-set! s j c)
                            (loop (+ i 1) (+ j 1))
                          ) ;begin
                        ) ;if
                      ) ;let
                    ) ;if
                  ) ;let
                ) ;let
              ) ;if
            ) ;if
          ) ;let
        ) ;if
      ) ;if
    ) ;define*

    ;; 0-clause BSD
    ;; Bill Schottstaedt
    ;; from S7 source repo: r7rs.scm
    (define* (string->vector s (start 0) (end #f))
      (if (not (or (string? s) (vector? s) (list? s) (bytevector? s)))
        (error 'type-error "string->vector: first argument must be a sequence")
        (let ((stop (or end (length s))))
          (if (or (not (exact-integer? start)) (not (exact-integer? stop)))
            (error 'type-error "string->vector: start and end must be integers")
            (if (or (< start 0) (> start stop) (> stop (length s)))
              (error 'out-of-range "string->vector: index out of range")
              (copy s (make-vector (- stop start)) start stop)
            ) ;if
          ) ;if
        ) ;let
      ) ;if
    ) ;define*

  ) ;begin
) ;define-library
