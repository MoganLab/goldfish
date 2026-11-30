;; parse-test-jobs
;; 解析 gf test 的 -j/--jobs 参数为并发 worker 数。
;;
;; 语法
;; ----
;; (parse-test-jobs args) => integer
;;
;; 参数
;; ----
;; args : list?，命令行参数列表，第一个元素是可执行文件路径
;;
;; 返回值
;; ------
;; 正整数，表示并发 worker 数。
;;
;; 说明
;; ----
;;   未指定         -> 按 CPU 核数 0.7 比例，向下取整，至少 1（默认值）
;;   0              -> 等于 CPU 核数（1:1 占满）
;;   (0, 1) 小数     -> 按比例，向下取整，至少 1
;;   >= 1 整数       -> 直接作为并发数
;;   其它（负数、>=1 小数）-> value-error

(import (scheme base)
        (liii check)
        (liii go)
        (liii goldtest-args))

(check-set-mode! 'report-failed)

(check-true (procedure? parse-test-jobs))

;; 默认（未指定 -j）按 0.7 比例
(check (parse-test-jobs '("bin/gf" "test"))
  => (max 1 (exact (floor (* 0.7 (go-worker-count))))))

;; 0 等于 CPU 核数
(check (parse-test-jobs '("bin/gf" "test" "-j" "0")) => (go-worker-count))

;; (0, 1) 小数按比例向下取整，至少 1
(check (parse-test-jobs '("bin/gf" "test" "-j" "0.5"))
  => (max 1 (exact (floor (* 0.5 (go-worker-count))))))
(check (parse-test-jobs '("bin/gf" "test" "-j" "0.1"))
  => (max 1 (exact (floor (* 0.1 (go-worker-count))))))

;; >= 1 整数直接作为并发数
(check (parse-test-jobs '("bin/gf" "test" "-j" "1")) => 1)
(check (parse-test-jobs '("bin/gf" "test" "-j" "8")) => 8)

;; 非法：负数报 value-error
(check-catch 'value-error (parse-test-jobs '("bin/gf" "test" "-j" "-2")))

;; 非法：>= 1 的小数报 value-error
(check-catch 'value-error (parse-test-jobs '("bin/gf" "test" "-j" "1.5")))

(check-report)
