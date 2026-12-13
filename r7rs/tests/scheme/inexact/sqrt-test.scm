;; sqrt
;; 计算给定数值的平方根。
;;
;; 语法
;; ----
;; (sqrt z)
;;
;; 参数
;; ----
;; z : number?
;; 被开方数，可以是整数、有理数、浮点数或复数。
;;
;; 返回值
;; ------
;; number?
;; 返回z的平方根。当z为负数时，返回复数值。
;;
;; 注意
;; ----
;; 1. 计算平方根函数√z
;; 2. 支持整数、有理数、浮点数、复数等各种数值类型
;; 3. 当z为负数时，返回复数形式的平方根（如√-1 = 0+1i）
;; 4. 返回值精确度与输入值类型保持一致：
;;    - 如果输入为精确值且结果可表示为精确值，则返回精确值
;;    - 如果输入为不精确值，则返回不精确值
;;    - 如果输入为负数，由于结果为复数，总是返回不精确值
;;
;; (sqrt 9) => 3
;; (sqrt 25.0) => 5.0
;; (sqrt 2) => 1.4142135623730951 (近似值)
;; (sqrt -1) => 0.0+1.0i
;; (sqrt -4) => 0.0+2.0i
;; (sqrt 0) => 0
;; (sqrt 0.0) => 0.0
;; (sqrt 1/4) => 1/2
;;
;; 说明
;; ----
;; 与 S7 原生函数 `s7-sqrt` 的区别：
;; - `sqrt` 先把精确负数转成不精确数再计算，保证负数一律返回复数结果
;;   （(sqrt -1) => 0.0+1.0i）；`s7-sqrt` 把参数原样交给 S7 内建计算。
;; - 对正数而言两者结果一致（(sqrt 9) => 3，(s7-sqrt 9) => 3）。
;; - `sqrt` 对非数值参数抛出 type-error，`s7-sqrt` 抛出 S7 原生错误。
;;
;; 选择建议：常规代码用 `sqrt`（R7RS 语义、负数行为明确、错误类型统一）；
;; 参数确定非负且只追求 S7 原生性能时用 `s7-sqrt`。
;;
;; 参见: gf doc liii/s7 "s7-sqrt"
;;
;; 错误处理
;; ------
;; type-error
;; 当参数不是数值时抛出错误。
;; wrong-number-of-args
;; 当参数数量不为1时抛出错误。
;;
;; sqrt 基本测试

(import (liii check) (scheme inexact) (scheme complex))
(check-set-mode! 'report-failed)

(check (sqrt 9) => 3)
(check (sqrt 25.0) => 5.0)
(check (sqrt 9/4) => 3/2)
(check
  (< (abs (- (sqrt 2.0) 1.4142135623730951)) 1e-10)
  =>
  #t
) ;check
;; sqrt 负数测试
(check (sqrt -1.0) => 0.0+1.0i)
(check (sqrt -1) => 0.0+1.0i)
(check (sqrt -4.0) => 0.0+2.0i)
(check (sqrt -4) => 0.0+2.0i)
(check (sqrt -2.25) => 0.0+1.5i)
;; sqrt 复数测试（R7RS 6.2.6：返回主值，实部非负，实部为 0 时虚部非负）
;; https://github.com/MoganLab/goldfish/issues/1843
(check (sqrt 3+4i) => 2.0+1.0i)
(check (sqrt (make-rectangular 3 4)) => 2.0+1.0i)
;; sqrt(i) = (1+i)/sqrt(2)，两个分量均为 1/sqrt(2)，用容差比较避免末位差异
(check
  (let ((w (sqrt 0.0+1.0i)) (s (/ 1.0 (sqrt 2.0))))
    (and
      (< (abs (- (real-part w) s)) 1e-14)
      (< (abs (- (imag-part w) s)) 1e-14)
    ) ;and
  ) ;let
  =>
  #t
) ;check
;; 真复数路径与负实数路径结果应一致：都是 0.0+1.0i
;; make-rectangular 虚部为精确 0 会堨缩成实数，故用非精确 0.0 构造零虚部复数
(check (sqrt -1.0+0.0i) => 0.0+1.0i)
(check (sqrt (make-rectangular -1.0 0.0)) => 0.0+1.0i)
(check (sqrt (make-rectangular 0.0 0.0)) => 0.0)
;; 主值平方应等于原复数（容差比较，避免浮点误差）
(check
  (let* ((z (make-rectangular 3.0 4.0))
         (w (sqrt z))
         (u (real-part w))
         (v (imag-part w))
         (re2 (- (* u u) (* v v)))
         (im2 (* 2.0 u v))
        ) ;
    (and
      (< (abs (- re2 (real-part z))) 1e-9)
      (< (abs (- im2 (imag-part z))) 1e-9)
    ) ;and
  ) ;let*
  =>
  #t
) ;check
;; sqrt 边界测试
(check (sqrt 0) => 0)
(check (sqrt 0.0) => 0.0)
(check (sqrt 1) => 1)
(check (sqrt 1.0) => 1.0)
;; sqrt 精度测试
(check (exact? (sqrt 4)) => #t)
(check (exact? (sqrt 4.0)) => #f)
(check (exact? (sqrt -1)) => #f)
(check (exact? (sqrt -1.0)) => #f)
;; sqrt 大型数值测试
(check (sqrt 10000) => 100)
(check (sqrt 1000000.0) => 1000.0)
;; 错误处理测试
(check-catch 'type-error (sqrt "hello"))
(check-catch 'type-error (sqrt 'symbol))
(check-catch 'wrong-number-of-args (sqrt))
(check-catch 'wrong-number-of-args (sqrt 1 2))

(check-report)
