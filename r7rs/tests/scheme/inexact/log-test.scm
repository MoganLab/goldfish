;; log
;; 计算对数函数。单个参数时计算自然对数(log base e)，两个参数时计算以第二个参数为底的对数。
;;
;; 语法
;; ----
;; (log z [base])
;;
;; 参数
;; ----
;; z : number?
;; 必须为数，计算对数值
;;
;; base : number? 可选
;; 必须为数，表示对数底
;;
;; 返回值
;; ------
;; number?
;; 对应的对数值。
;;
;; 注意
;; ----
;; 1. 单个参数：计算自然对数ln(z) = log_e(z)
;; 2. 两个参数：计算log_base(z) = log(z)/log(base)
;; 3. 支持各种数值类型
;; 4. 注意参数必须为正数且不等于1
;; 5. 精确性：R7RS-small 6.2.6 把单参数 (log z) 与两参数 (log z1 z2)
;;    均标为 inexact library procedure，结果必须是非精确数；即便结果为
;;    整数或简单有理数（如 (log 100 10) => 2.0、(log 2 4) => 0.5）
;;    也返回非精确值。
;;
;; 错误处理
;; ------
;; out-of-range
;; 当z <= 0或base <= 0时抛出错误。
;; type-error
;; 当参数类型错误时抛出错误。
;; wrong-number-of-args
;; 当参数数量不为1或2个时抛出错误。
;; log 基本自然对数测试

(import (liii check) (scheme inexact))
(check-set-mode! 'report-failed)

(check (log 1) => 0.0)
(check (log (exp 1)) => 1.0)
(check (log 2) => 0.6931471805599453)
;; log 双参数对数测试（R7RS 6.2.6：两参数 log 恒返回非精确数）
(check (log 100 10) => 2.0)
(check (log 8 2) => 3.0)
(check (log 16 2) => 4.0)
;; log 通用对数测试
(check (log 10 10) => 1.0)
(check (log 4096 2) => 12.0)
(check (log 1 10) => 0.0)
;; log 有理数测试
(check (log 2 4) => 0.5)
(check (log 1/2 2) => -1.0)
(check (log 9 3) => 2.0)
;; log 浮点数对数测试
(check (log 2.718281828459045) => 1.0)
(check (log 0.1 10) => -0.9999999999999998)
;; 相互验证测试
(check (log (exp 3)) => 3.0)
(check (exp (log 5)) => 4.999999999999999)
;; 错误处理测试
(check (log 0) => -inf.0+3.141592653589793i)
(check (log -1) => 0.0+3.141592653589793i)
(check (log 3 1) => +inf.0)
(check-catch 'out-of-range (log 10 0))
(check-catch 'type-error (log "a"))
(check-catch 'wrong-number-of-args (log))
(check-catch 'wrong-number-of-args (log 12 4 5))

;; 回归测试：https://github.com/MoganLab/goldfish/issues/1838
;; 在 Windows/MSVC（HAVE_COMPLEX_NUMBERS=0）构建上，进入复数分支会让进程崩溃
;; （访问违例 0xC0000005），guard / with-exception-handler 都拦不住。修复后这些
;; 用例必须在所有平台上正常返回复数（与 POSIX 的 clog 路径数学等价），而不是崩溃。
;; check-approx 的比较器对复数取差会报错，因此分别比较实部与虚部，容许末位误差。

;; 单参数复数
(check-approx (real-part (log 1.0+2.0i))
  =>
  0.8047189562170503
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (imag-part (log 1.0+2.0i))
  =>
  1.1071487177940904
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (real-part (log -1.0+0.0i)) => 0.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (imag-part (log -1.0+0.0i))
  =>
  3.141592653589793
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (log 1.0+0.0i) => 0.0 :rel-tol 1e-12 :abs-tol 1e-12)
;; 两参数：真数为复数 / 负数 / 零（曾崩溃的用例）
(check-approx (real-part (log 1.0+2.0i 10))
  =>
  0.3494850021680094
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (imag-part (log 1.0+2.0i 10))
  =>
  0.480828578784234
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (real-part (log -1 10)) => 0.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (imag-part (log -1 10))
  =>
  1.3643763538418412
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
;; (log 0 10) / (log 0.0 10)：真数为 0 时复数对数 log(0) 的虚部约定因平台/路径而异
;; （POSIX 走 clog 除法会得到 -nan.0，Windows 走 s7i_divide_p_pp 得到 0.0），
;; 且数学上本就未定义。这里只断言“不崩溃且实部为 -inf.0”，不锁定虚部。
(check-approx (real-part (log 0 10)) => -inf.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (real-part (log 0.0 10)) => -inf.0 :rel-tol 1e-12 :abs-tol 1e-12)
;; 两参数：底数为负 / 负浮点
(check-approx (real-part (log 100 -2))
  =>
  0.3084099539185053
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (imag-part (log 100 -2))
  =>
  -1.3978249824829947
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (real-part (log 100 -2.0))
  =>
  0.3084099539185053
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (imag-part (log 100 -2.0))
  =>
  -1.3978249824829947
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
;; 两参数：底数为 2 且真数为复数（曾崩溃的底数-2 分支）
(check-approx (real-part (log 1.0+2.0i 2))
  =>
  1.1609640474436813
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
(check-approx (imag-part (log 1.0+2.0i 2))
  =>
  1.5972779646881086
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx
;; 底数为 2 且真数为零/负数（底数-2 分支的退化用例）。
;; (log 0 2) 走标量乘法路径：clog(0)*LOG_2 = -inf+0i，实部 -inf.0、虚部 0.0 在所有
;; 平台一致；
;; (log -1 2) = clog(-1)*LOG_2 = 0+i*PI*LOG_2，数学上良定义且跨平台一致。
(check-approx (real-part (log 0 2)) => -inf.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (imag-part (log 0 2)) => 0.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (real-part (log -1 2)) => 0.0 :rel-tol 1e-12 :abs-tol 1e-12)
(check-approx (imag-part (log -1 2))
  =>
  4.532360141827193
  :rel-tol 1e-12
  :abs-tol 1e-12
) ;check-approx

(check-report)
