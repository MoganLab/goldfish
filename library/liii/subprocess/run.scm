;;
;; Copyright (C) 2024 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;

(define-library (liii subprocess run)
  (export run run-either %run-values %symbol-keyword? %split-args %run-stdio
    %check-stdin-input-conflict %check-input-type %check-cwd-conflict
    %check-timeout
  ) ;export
  (import (scheme base)
    (liii either)
    (liii error)
    (liii list)
    (liii os)
    (liii path)
    (liii string)
    (liii subprocess process-error)
    (liii subprocess registry)
    (liii subprocess process)
  ) ;import
  (begin

    (define (%string-prefix? str prefix)
      (let ((len-str (string-length str)) (len-pre (string-length prefix)))
        (and (>= len-str len-pre) (string=? (substring str 0 len-pre) prefix))
      ) ;let
    ) ;define

    ;; 只判断 shell 字符串的“命令名”是否为 cd：按 ; && || | 与换行切分命令段，
    ;; 取每段首个 token。此前用 " cd " 子串匹配，`echo "a cd b"` 会被误报；
    ;; `ls;cd /tmp` 又因分号紧邻而漏报。列表命令只比对首元素是否 'cd / "cd"，
    ;; 不再对首元素递归套用字符串规则（'("cd /tmp" ...) 这类参数不应误报）。
    (define (%shell-cd? str)
      (let ((len (string-length str)))
        (let loop
          ((i 0) (start 0))
          (cond ((= i len) (%cd-segment? str start len))
                ((memv (string-ref str i) '(#\; #\| #\& #\newline))
                 (or (%cd-segment? str start i) (loop (+ i 1) (+ i 1)))
                ) ;
                (else (loop (+ i 1) start))
          ) ;cond
        ) ;let
      ) ;let
    ) ;define

    (define (%cd-segment? str start end)
      (let ((i (%skip-space str start end)))
        (and (< i end)
          (let ((j (%token-end str i end)))
            (string=? (substring str i j) "cd")
          ) ;let
        ) ;and
      ) ;let
    ) ;define

    (define (%skip-space str i end)
      (if (and (< i end) (memv (string-ref str i) '(#\space #\tab)))
        (%skip-space str (+ i 1) end)
        i
      ) ;if
    ) ;define

    (define (%token-end str i end)
      (if
        (and (< i end) (not (memv (string-ref str i) '(#\space #\tab))))
        (%token-end str (+ i 1) end)
        i
      ) ;if
    ) ;define

    (define (%cd-command? command)
      (cond ((string? command) (%shell-cd? command))
            ((and (pair? command) (list? command))
             (let ((first (car command)))
               (cond ((eq? first 'cd) #t)
                     ((string? first) (%shell-cd? first))
                     (else #f)
               ) ;cond
             ) ;let
            ) ;
            (else #f)
      ) ;cond
    ) ;define

    (define (%check-cwd-conflict command cwd)
      (when (and cwd (%cd-command? command))
        (value-error "Cannot set :cwd when command explicitly contains cd")
      ) ;when
    ) ;define

    (define (%command->exec-spec command)
      (cond ((string? command) command)
            ((not (proper-list? command))
             (type-error (format #f
                           "Command must be a proper list or a string, got: ~a"
                           (object->string command)
                         ) ;format
             ) ;type-error
            ) ;
            ((and (pair? command) (symbol? (car command)))
             (%resolve-symbol-command (car command) (cdr command))
            ) ;
            ((and (pair? command) (string? (car command)))
             (%resolve-symbol-command (string->symbol (car command)) (cdr command))
            ) ;
            (else
              (value-error
                (let ((suggestion
                        (if (and (pair? command) (string? (car command)))
                          (format #f "'(~a ...)" (string->symbol (car command)))
                          "'(xxx \"yyy\" \"zzz\")"
                        ) ;if
                      ) ;suggestion
                     ) ;
                  (format #f
                    "Command list must start with a symbol, e.g. ~a, got: ~a"
                    suggestion
                    (object->string command)
                  ) ;format
                ) ;let
              ) ;value-error
            ) ;else
      ) ;cond
    ) ;define

    ;; :stdin 显式指定输入来源时以 :stdin 为准，与之不兼容的 :input 必须
    ;; 在派生任何进程前报错，而非静默丢弃：C++ 侧 stdin 分支顺序为
    ;; path → guard → null/discard → input，显式来源下 input 写线程条件
    ;; （input && in_pipe && !stdin_guard）永不成立；'guard 还会让子进程
    ;; 读到哨兵字节后反被误报 'stdin-read；'inherit 在 run 路径被 C++ 忽略
    ;; 而在 run-pipe 直通宿主，两个入口语义相反。故仅 :stdin #f / 'pipe
    ;; 允许搭配 :input，其余组合一律抛 value-error。
    (define (%check-stdin-input-conflict caller stdin input)
      (when (and input stdin (not (eq? stdin 'pipe)))
        (value-error (format #f
                       "~a: :stdin ~a cannot be combined with :input"
                       caller
                       (object->string stdin)
                     ) ;format
        ) ;value-error
      ) ;when
    ) ;define

    ;; :input 只接受 string / bytevector（与 process-write-stdin 对齐）。
    ;; 必须在派生任何进程前拒绝：否则 run 路径 C++ 静默忽略非字符串输入，
    ;; run-pipe 则在首级派生后才在 process-write-stdin 抛错并泄漏子进程。
    (define (%check-input-type caller input)
      (unless (or (not input) (string? input) (bytevector? input))
        (type-error (format #f "~a: :input must be a string or bytevector" caller))
      ) ;unless
    ) ;define

    ;; :timeout 统一校验：必须是正实数。此前 run/%run-values 不校验，非数字
    ;; 被 C++ 静默跳过（等价无超时）、负数同样关闭超时；run-pipe 则把负数当
    ;; 立即超时、非数字在派生进程后才抛原始 s7 报错。统一在派生前拒绝。
    (define (%check-timeout caller timeout)
      (when timeout
        (unless (real? timeout)
          (type-error (format #f "~a: :timeout must be a real number" caller))
        ) ;unless
        (unless (> timeout 0)
          (value-error (format #f "~a: :timeout must be a positive number" caller))
        ) ;unless
      ) ;when
    ) ;define

    (define (%run-values command . opts)
      (let ((cwd (%keyword-value :cwd opts #f))
            (env (%keyword-value :env opts #f))
            (input (%keyword-value :input opts #f))
            (timeout (%keyword-value :timeout opts #f))
            (stdout (%keyword-value :stdout opts #f))
            (stdout-mode (%keyword-value :stdout-mode opts #f))
            (stderr (%keyword-value :stderr opts #f))
            (stderr-mode (%keyword-value :stderr-mode opts #f))
            (stdin (%keyword-value :stdin opts #f))
            (cmd-spec (%command->exec-spec command))
           ) ;
        (%check-cwd-conflict command cwd)
        (%check-timeout "run" timeout)
        (when (string? cmd-spec)
          (%check-string-command cmd-spec)
        ) ;when
        (set! cwd (%normalize-cwd "run" cwd))
        (set! stdout
          (%normalize-stream-spec "run"
            :stdout stdout
            '(capture discard inherit tee)
            'capture
            #f
          ) ;%normalize-stream-spec
        ) ;set!
        (set! stderr
          (%normalize-stream-spec "run"
            :stderr stderr
            '(capture discard inherit tee stdout)
            'capture
            #f
          ) ;%normalize-stream-spec
        ) ;set!
        (set! stdin
          (%normalize-stream-spec "run"
            :stdin stdin
            '(inherit discard pipe null guard)
            #f
            #f
          ) ;%normalize-stream-spec
        ) ;set!
        ;; run 路径（C++ g_subprocess-run-values）只支持 null/discard/guard/路径：
        ;; 'pipe / 'inherit / 上游进程在此被静默忽略，必须显式拒绝而非静默降级。
        (when (or (eq? stdin 'pipe) (eq? stdin 'inherit) (process? stdin))
          (value-error (format #f
                         "run: :stdin ~a is not supported by run; use process-spawn"
                         (object->string stdin)
                       ) ;format
          ) ;value-error
        ) ;when
        (%check-stdin-input-conflict "run" stdin input)
        (%check-input-type "run" input)
        (unless (%valid-env? env)
          (type-error "run-values: :env must be a list of (key . value) string pairs")
        ) ;unless
        ;; cwd 经 attr.curdir 传给 C++ 在子进程内生效，不在父进程 chdir：
        ;; 当前目录是进程级状态，并行 worker 各自 chdir 会互相污染，
        ;; 且异常路径可能跳过恢复（CI 并行测试随机失败的根因之一）。
        ;; 仅 lambda 自定义命令在父进程执行，需要临时 chdir 并用
        ;; dynamic-wind 保证恢复。
        (let-values (((out err code)
                      (cond
                       ((and (pair? cmd-spec) (eq? (car cmd-spec) 'lambda))
                        (if cwd
                          (let ((saved (getcwd)))
                            (dynamic-wind (lambda () (chdir cwd))
                              (lambda () (apply (cadr cmd-spec) (cddr cmd-spec)) (values "" "" 0))
                              (lambda () (chdir saved))
                            ) ;dynamic-wind
                          ) ;let
                          (begin
                            (apply (cadr cmd-spec) (cddr cmd-spec))
                            (values "" "" 0)
                          ) ;begin
                        ) ;if
                       ) ;
                       ((pair? cmd-spec)
                        (g_subprocess-run-values cmd-spec cwd env input timeout
                          stdout stdout-mode stderr stderr-mode stdin
                        ) ;g_subprocess-run-values
                       ) ;
                       (else (g_subprocess-run-values cmd-spec cwd env input
                               timeout stdout stdout-mode stderr stderr-mode
                               stdin
                             ) ;g_subprocess-run-values
                       ) ;else
                      ) ;cond
                     ) ;
                    ) ;
          (values out err code)
        ) ;let-values
      ) ;let
    ) ;define

    ;; run/run-either 的公共执行体：guarded stdin 被实际读取时（code -3）
    ;; 抛 'stdin-read，由调用方转为宿主错误；其余语义与 %run-values 一致。
    (define (%run-stdio command opts)
      (let-values (((out err code) (apply %run-values command opts)))
        (when (= code -3)
          (error 'stdin-read "subprocess read from guarded stdin")
        ) ;when
        (values out err code)
      ) ;let-values
    ) ;define

    (define (run command . opts)
      (let ((cwd (%keyword-value :cwd opts #f))
            (env (%keyword-value :env opts #f))
            (input (%keyword-value :input opts #f))
            (timeout (%keyword-value :timeout opts #f))
            (stdout (%keyword-value :stdout opts #f))
            (stderr (%keyword-value :stderr opts #f))
            (stdin (%keyword-value :stdin opts #f))
            (cmd-spec (%command->exec-spec command))
           ) ;
        (%check-cwd-conflict command cwd)
        (%check-timeout "run" timeout)
        (when (string? cmd-spec)
          (%check-string-command cmd-spec)
        ) ;when
        ;; 不再父进程 chdir：子进程命令的 cwd 由 attr.curdir 生效；
        ;; 简单字符串命令带 :cwd 时也走 g_subprocess-run-values 而非 os-call。
        (cond
         ((and (pair? cmd-spec) (eq? (car cmd-spec) 'lambda))
          ;; lambda 自定义命令在父进程执行，需要临时 chdir 并保证恢复
          (if cwd
            (let ((saved (getcwd)))
              (dynamic-wind (lambda () (chdir cwd))
                (lambda () (apply (cadr cmd-spec) (cddr cmd-spec)) 0)
                (lambda () (chdir saved))
              ) ;dynamic-wind
            ) ;let
            (begin
              (apply (cadr cmd-spec) (cddr cmd-spec))
              0
            ) ;begin
          ) ;if
         ) ;
         ((or (pair? cmd-spec) cwd env input timeout stdout stderr stdin)
          (let-values (((out err code)
                        (%run-stdio command
                          (list
                            :cwd     cwd
                            :env     env
                            :input   input
                            :timeout timeout
                            :stdout  (or stdout 'inherit)
                            :stderr  (or stderr 'inherit)
                            :stdin   stdin
                          ) ;list
                        ) ;%run-stdio
                       ) ;
                      ) ;
            code
          ) ;let-values
         ) ;
         (else (os-call cmd-spec))
        ) ;cond
      ) ;let
    ) ;define

    (define (run-either command . opts)
      (let-values (((out err code) (%run-stdio command opts)))
        (if (zero? code)
          (from-right out)
          (from-left (make-process-error code err out command))
        ) ;if
      ) ;let-values
    ) ;define

    (define (%symbol-keyword? sym)
      (and (symbol? sym)
        (let ((s (symbol->string sym)))
          (and (> (string-length s) 0) (char=? (string-ref s 0) #\:))
        ) ;let
      ) ;and
    ) ;define

    (define (%split-args args)
      (let loop
        ((rev (reverse args)) (opts '()))
        (cond ((null? rev) (values '() opts))
              ((and (pair? (cdr rev)) (%symbol-keyword? (cadr rev)))
               (loop (cddr rev) (append (list (cadr rev) (car rev)) opts))
              ) ;
              (else (values (reverse rev) opts))
        ) ;cond
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
