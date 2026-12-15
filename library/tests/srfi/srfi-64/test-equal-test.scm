;; test-equal
;; 使用 equal? 断言两个表达式结构相等。
;;
;; 语法
;; ----
;; (test-equal expected expression)
;; (test-equal test-name expected expression)
;;
;; 参数
;; ----
;; test-name : string? (可选)
;; 测试用例名称。
;; expected : any
;; 期望值。
;; expression : any
;; 待求值表达式。
;;
;; 返回值
;; ----
;; unspecified

(import (scheme base) (scheme inexact) (srfi srfi-64))

(define (%run-tests thunk)
  (let ((r (test-runner-null)))
    (test-runner-on-final! r
      (lambda (runner)
        (when (or (> (test-runner-fail-count runner) 0)
                (> (test-runner-xpass-count runner) 0)
              ) ;or
          (error "SRFI-64 test failed")
        ) ;when
      ) ;lambda
    ) ;test-runner-on-final!
    (test-with-runner r (thunk))
  ) ;let
) ;define

(%run-tests (lambda ()
              (test-begin "equal")
              (test-equal '(1 2 3) (list 1 2 3))
              (test-equal "named" "abc" (string-append "a" "bc"))
              ;; [1861] %test-comp2body 的模板绑定 exp 不得捕获被测表达式中的 exp
              (test-equal 1.0 (inexact (exp 0)))
              (test-equal 20.085536923187668 (exp 3))
              (test-equal 1.0 (log (exp 1)))
              (test-equal 42.0 (log (exp 42)))
              (test-end "equal")
            ) ;lambda
) ;%run-tests
