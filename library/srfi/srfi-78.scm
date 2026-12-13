;; <PLAINTEXT>
;; Copyright (c) 2005-2006 Sebastian Egner.
;; 
;; Permission is hereby granted, free of charge, to any person obtaining
;; a copy of this software and associated documentation files (the
;; ''Software''), to deal in the Software without restriction, including
;; without limitation the rights to use, copy, modify, merge, publish,
;; distribute, sublicense, and/or sell copies of the Software, and to
;; permit persons to whom the Software is furnished to do so, subject to
;; the following conditions:
;; 
;; The above copyright notice and this permission notice shall be
;; included in all copies or substantial portions of the Software.
;; 
;; THE SOFTWARE IS PROVIDED ``AS IS'', WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
;; LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
;; OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
;; WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
;; 
;; -----------------------------------------------------------------------
;; 
;; Lightweight testing (reference implementation)
;; ==============================================
;;
;; Sebastian.Egner@philips.com
;; in R5RS + SRFI 23 (error) + SRFI 42 (comprehensions)
;;
;; history of this file:
;;   SE, 25-Oct-2004: first version based on code used in SRFIs 42 and 67
;;   SE, 19-Jan-2006: (arg ...) made optional in check-ec
;;
;; Naming convention "check:<identifier>" is used only internally.
;;
;; Copyright (c) 2024 The Goldfish Scheme Authors
;; Follow the same License as the original one

(define-library (srfi srfi-78)
  (import (scheme base) (scheme inexact))
  (export check check-set-mode! check-report check-reset! check-passed?
    check-failed?
  ) ;export
  (begin

    (define check:write display)

    ;; NaN 判定：非数值一律视为非 NaN，不依赖 nan? 对非数值的宽容行为。
    (define (check:nan? obj)
      (and (number? obj) (nan? obj))
    ) ;define

    (define (check:display-nan-hint)
      (display "; hint: actual 与 expected 都是 NaN，equal? 对 NaN 恒为 #f")
      (newline)
      (display ";       （R7RS 6.1 未指定 NaN 的相等行为，goldfish 按 IEEE 754 处理）"
      ) ;display
      (newline)
      (display "; hint: 断言 NaN 值本身请改用 (liii check) 的 (check-nan expr => expected)，"
      ) ;display
      (newline)
      (display ";       或断言谓词 (check (nan? expr) => #t)")
      (newline)
    ) ;define

    ;; 比较语义不变：仍调用传入的比较器（默认 equal?）。
    ;; 仅在默认 equal? 判不等、且两边都是 NaN 时输出提示，避免 actual 与 expected
    ;; 打印出来一模一样却失败。
    (define (check:compare equal actual expected)
      (if (equal actual expected)
        #t
        (begin
          (when (and (eq? equal equal?) (check:nan? actual) (check:nan? expected))
            (check:display-nan-hint)
          ) ;when
          #f
        ) ;begin
      ) ;if
    ) ;define

    (define check:mode #f)

    (define (check-set-mode! mode)
      (set! check:mode
        (case mode
         ((off) 0)
         ((summary) 1)
         ((report-failed) 10)
         ((report) 100)
         (else (error "unrecognized mode" mode))
        ) ;case
      ) ;set!
    ) ;define

    (check-set-mode! 'report)

    (define check:correct 0)
    (define check:failed '())

    (define (check-reset!)
      (set! check:correct 0)
      (set! check:failed '())
    ) ;define

    (define (check:add-correct!)
      (set! check:correct (+ check:correct 1))
    ) ;define

    (define (check:add-failed! expression actual-result expected-result file
              line call-stack
            ) ;check:add-failed!
      (set! check:failed
        (cons (list expression actual-result expected-result file line call-stack)
          check:failed
        ) ;cons
      ) ;set!
    ) ;define

    (define (check:get-source-location expr)
      (if (pair? expr)
        (list (or (pair-filename expr) "unknown") (or (pair-line-number expr) 0))
        (list "unknown" 0)
      ) ;if
    ) ;define

    (define (check:get-stacktrace-safely)
      (let ((stack (stacktrace)))
        (if (and (string? stack) (> (string-length stack) 0))
          stack
          "[no stacktrace available]"
        ) ;if
      ) ;let
    ) ;define

    (define (check:report-expression expression)
      (newline)
      (check:write expression)
      (display " => ")
      (flush-output-port)
    ) ;define

    (define (check:report-actual-result actual-result)
      (check:write actual-result)
      (display " ; ")
      (flush-output-port)
    ) ;define

    (define (check:report-correct cases)
      (display "correct")
      (if (not (= cases 1))
        (begin
          (display " (")
          (display cases)
          (display " cases checked)")
        ) ;begin
      ) ;if
      (newline)
    ) ;define

    (define (check:report-failed expected-result)
      (display "*** failed ***")
      (newline)
      (display "; expected result: ")
      (check:write expected-result)
      (newline)
    ) ;define

    (define (report-location-and-stacktrace location-info call-stack)
      (unless (and (string=? "unknown" (car location-info)) (zero? (cadr location-info)))
        (display "; position: ")
        (display (car location-info))
        (display ":")
        (display (cadr location-info))
        (newline)
      ) ;unless
      (display "; stacktrace:")
      (newline)
      (display call-stack)
      (newline)
    ) ;define

    (define (check-passed? expected-total-count)
      (and (= (length check:failed) 0) (= check:correct expected-total-count))
    ) ;define

    (define (check-failed?)
      (>= (length check:failed) 1)
    ) ;define

    (define (check:proc expression thunk equal expected-result)
      (let ((location-info (check:get-source-location expression)))
        (case check:mode
         ((0) #f)
         ((1)
          (let ((actual-result (thunk)))
            (if (check:compare equal actual-result expected-result)
              (check:add-correct!)
              (let ((call-stack (check:get-stacktrace-safely)))
                (check:add-failed! expression
                  actual-result
                  expected-result
                  (car location-info)
                  (cadr location-info)
                  call-stack
                ) ;check:add-failed!
              ) ;let
            ) ;if
          ) ;let
         ) ;
         ((10)
          (let ((actual-result (thunk)))
            (if (check:compare equal actual-result expected-result)
              (check:add-correct!)
              (let ((call-stack (check:get-stacktrace-safely)))
                (begin
                  (check:report-expression expression)
                  (check:report-actual-result actual-result)
                  (check:report-failed expected-result)
                  (report-location-and-stacktrace location-info call-stack)
                  (check:add-failed! expression
                    actual-result
                    expected-result
                    (car location-info)
                    (cadr location-info)
                    call-stack
                  ) ;check:add-failed!
                ) ;begin
              ) ;let
            ) ;if
          ) ;let
         ) ;
         ((100)
          (check:report-expression expression)
          (let ((actual-result (thunk)))
            (check:report-actual-result actual-result)
            (if (check:compare equal actual-result expected-result)
              (begin
                (check:report-correct 1)
                (check:add-correct!)
              ) ;begin
              (let ((call-stack (check:get-stacktrace-safely)))
                (begin
                  (check:report-failed expected-result)
                  (report-location-and-stacktrace location-info call-stack)
                  (check:add-failed! expression
                    actual-result
                    expected-result
                    (car location-info)
                    (cadr location-info)
                    call-stack
                  ) ;check:add-failed!
                ) ;begin
              ) ;let
            ) ;if
          ) ;let
         ) ;
         (else (error "unrecognized check:mode" check:mode))
        ) ;case
      ) ;let
    ) ;define

    (define-syntax check
      (syntax-rules (=>)
        ((check expr => expected) (check expr (=> equal?) expected))
        ((check expr (=> equal) expected)
         (check:proc 'expr (lambda () expr) equal expected)
        ) ;
      ) ;syntax-rules
    ) ;define-syntax

    (define (check-report)
      (if (>= check:mode 1)
        (begin
          (newline)
          (display "; *** checks *** : ")
          (display check:correct)
          (display " correct, ")
          (display (length check:failed))
          (display " failed.")
          (newline)
        ) ;begin
      ) ;if
    ) ;define

  ) ;begin
) ;define-library
