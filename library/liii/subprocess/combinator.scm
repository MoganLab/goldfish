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

(define-library (liii subprocess combinator)
  (export run-and run-or run-sequence run-pipe run-if run-when)
  (import (scheme base)
    (liii either)
    (liii error)
    (liii subprocess process)
    (liii subprocess run)
    (liii subprocess internal pipe)
  ) ;import
  (begin

    (define %combinator-keywords
      '(:cwd :env :timeout :input :stdin :stdout :stderr)
    ) ;define

    (define (%unknown-combinator-keyword caller keyword)
      (value-error (format #f "~a: unknown keyword ~a" caller keyword))
    ) ;define

    (define (%combinator-args caller args)
      (let-values (((commands opts) (%split-args args)))
        (let validate-options
          ((rest opts))
          (unless (null? rest)
            (unless (memq (car rest) %combinator-keywords)
              (%unknown-combinator-keyword caller (car rest))
            ) ;unless
            (validate-options (cddr rest))
          ) ;unless
        ) ;let
        (let validate-commands
          ((rest commands))
          (unless (null? rest)
            (when (%symbol-keyword? (car rest))
              (if (memq (car rest) %combinator-keywords)
                (value-error (format #f "~a: missing value for keyword ~a" caller (car rest)))
                (%unknown-combinator-keyword caller (car rest))
              ) ;if
            ) ;when
            (validate-commands (cdr rest))
          ) ;unless
        ) ;let
        (values commands opts)
      ) ;let-values
    ) ;define

    (define (%combinator-keyword-present? key opts)
      (let loop
        ((rest opts))
        (cond ((null? rest) #f)
              ((eq? (car rest) key) #t)
              ((pair? (cdr rest)) (loop (cddr rest)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (%combinator-timeout opts default)
      (if (%combinator-keyword-present? :timeout opts)
        (%keyword-value :timeout opts #f)
        default
      ) ;if
    ) ;define

    (define (%combinator-command-options opts first? apply-stream-options? timeout)
      (list
        :cwd     (%keyword-value :cwd opts #f)
        :env     (%keyword-value :env opts #f)
        :timeout timeout
        :input   (if first? (%keyword-value :input opts #f) #f)
        :stdin   (if first? (%keyword-value :stdin opts #f) #f)
        :stdout
        (if apply-stream-options?
          (or (%keyword-value :stdout opts #f) 'inherit)
          'inherit
        ) ;if
        :stderr
        (if apply-stream-options?
          (or (%keyword-value :stderr opts #f) 'inherit)
          'inherit
        ) ;if
      ) ;list
    ) ;define

    (define (%run-combinator-command runner command opts first?
              apply-stream-options? timeout
            ) ;%run-combinator-command
      (apply runner
        command
        (%combinator-command-options opts first? apply-stream-options? timeout)
      ) ;apply
    ) ;define

    (define (run-and . args)
      (let-values (((commands opts) (%combinator-args "run-and" args)))
        (let ((timeout (%combinator-timeout opts #f)))
          (%check-timeout "run-and" timeout)
          (let loop
            ((cmds commands) (first? #t))
            (cond ((null? cmds) (from-right 0))
                  (else
                    (let ((res (%run-combinator-command run-either
                                 (car cmds)
                                 opts
                                 first?
                                 (null? (cdr cmds))
                                 timeout
                               ) ;%run-combinator-command
                          ) ;res
                         ) ;
                      (if (either-right? res)
                        (if (null? (cdr cmds)) (either-map (lambda (_) 0) res) (loop (cdr cmds) #f))
                        res
                      ) ;if
                    ) ;let
                  ) ;else
            ) ;cond
          ) ;let
        ) ;let
      ) ;let-values
    ) ;define

    (define (run-or . args)
      (let-values (((commands opts) (%combinator-args "run-or" args)))
        (let ((timeout (%combinator-timeout opts #f)))
          (%check-timeout "run-or" timeout)
          (let loop
            ((cmds commands) (first? #t))
            (cond ((null? cmds) (from-right 0))
                  (else
                    (let ((res (%run-combinator-command run-either (car cmds) opts first? #t timeout)))
                      (cond ((either-right? res) (from-right 0))
                            ((null? (cdr cmds)) res)
                            (else (loop (cdr cmds) #f))
                      ) ;cond
                    ) ;let
                  ) ;else
            ) ;cond
          ) ;let
        ) ;let
      ) ;let-values
    ) ;define

    (define (run-sequence . args)
      (let-values (((commands opts) (%combinator-args "run-sequence" args)))
        (let ((timeout (%combinator-timeout opts #f)))
          (%check-timeout "run-sequence" timeout)
          (let loop
            ((cmds commands) (last-res (from-right 0)) (first? #t))
            (if (null? cmds)
              last-res
              (let ((res (%run-combinator-command run-either (car cmds) opts first? #t timeout)))
                (loop (cdr cmds) (either-map (lambda (_) 0) res) #f)
              ) ;let
            ) ;if
          ) ;let
        ) ;let
      ) ;let-values
    ) ;define

    (define (run-pipe . args)
      (let-values (((commands opts) (%split-args args)))
        (let ((cwd (%keyword-value :cwd opts #f))
              (env (%keyword-value :env opts #f))
              (timeout (%keyword-value :timeout opts #f))
              (input (%keyword-value :input opts #f))
              (stdin (%keyword-value :stdin opts #f))
              (stderr (%keyword-value :stderr opts #f))
             ) ;
          ;; 显式 :stdin 优先于 :input（见 %pipe-spawn-all），不兼容的组合
          ;; 会静默丢弃输入；非法 :input 类型会在首级派生后才报错并泄漏
          ;; 子进程；均必须在派生任何进程前拒绝。
          (%check-timeout "run-pipe" timeout)
          (%check-stdin-input-conflict "run-pipe" stdin input)
          (%check-input-type "run-pipe" input)
          ;; run-pipe 非交互：'pipe 仅用于搭配 :input（由写线程写入并关闭写端）。
          ;; 单独给 'pipe 会建一条永不写入/关闭的管道，首级读 stdin 只能等超时，
          ;; 必须在派生任何进程前拒绝。
          (when (and (eq? stdin 'pipe) (not input))
            (value-error "run-pipe: :stdin 'pipe requires :input; run-pipe is non-interactive"
            ) ;value-error
          ) ;when
          (let ((stderr-mode (%pipe-stderr-mode stderr)))
            (if (null? commands)
              (from-right "")
              ;; spawned 盒在派生前就对清理分支可见：部分派生失败时
              ;; 已派生成员也能被终止，不产生孤儿进程。
              (let ((spawned (list '())))
                (dynamic-wind (lambda () #f)
                  (lambda ()
                    (%pipe-spawn-all commands cwd env input stdin stderr-mode spawned)
                    (%pipe-wait-and-read (reverse (car spawned)) input timeout)
                  ) ;lambda
                  (lambda () (%pipe-close-all spawned))
                ) ;dynamic-wind
              ) ;let
            ) ;if
          ) ;let
        ) ;let
      ) ;let-values
    ) ;define

    (define (run-if condition then-cmd else-cmd . args)
      (let-values (((commands opts) (%combinator-args "run-if" args)))
        (unless (null? commands)
          (value-error "run-if: unexpected positional argument")
        ) ;unless
        (let ((condition-timeout (%combinator-timeout opts 30))
              (branch-timeout (%combinator-timeout opts #f))
             ) ;
          (%check-timeout "run-if" condition-timeout)
          (let ((chosen-cmd (if (zero? (%run-combinator-command run condition opts #t #t condition-timeout))
                              then-cmd
                              else-cmd
                            ) ;if
                ) ;chosen-cmd
               ) ;
            (let ((res (%run-combinator-command run-either chosen-cmd opts #f #t branch-timeout))
                 ) ;
              (either-map (lambda (_) 0) res)
            ) ;let
          ) ;let
        ) ;let
      ) ;let-values
    ) ;define

    (define (run-when condition command . args)
      (let-values (((commands opts) (%combinator-args "run-when" args)))
        (unless (null? commands)
          (value-error "run-when: unexpected positional argument")
        ) ;unless
        (let ((condition-timeout (%combinator-timeout opts 30))
              (branch-timeout (%combinator-timeout opts #f))
             ) ;
          (%check-timeout "run-when" condition-timeout)
          (if (zero? (%run-combinator-command run condition opts #t #t condition-timeout))
            (from-right 0)
            (let ((res (%run-combinator-command run-either command opts #f #t branch-timeout)))
              (either-map (lambda (_) 0) res)
            ) ;let
          ) ;if
        ) ;let
      ) ;let-values
    ) ;define

  ) ;begin
) ;define-library
