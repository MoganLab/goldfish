;; 提示（hint）扫描器的健壮性测试。
;;
;; 未捕获的 unbound-variable 在打印错误时会扫描 *load-path* 寻找
;; “该函数在哪个库导出”的提示。旧实现用 s7 reader 读取源码文件：
;;  1. 扫描到当前 reader 无法解析的文件时会再次抛错；
;;  2. 错误处理路径里的二次抛错会让 s7 在构造 stacktrace 时段错误。
;; 现在改为纯文本 s-expression 扫描，本测试确保：
;;  - 坏文件（未闭合字符串、括号不平衡、嵌套过深）被跳过；
;;  - 原始字符串等 goldfish reader 扩展不会破坏扫描；
;;  - 注释、#; datum comment、rename 导出都按语义处理；
;;  - CLI 在坏文件存在时仍然给出提示并以普通错误码退出（不崩溃）。
;;
;; 扫描必须无条件有界（issue #1827）：*load-path* 被改成向上相对路径
;; （"." ".." "../.." ... 串联）后，旧实现会退化成整盘/整个用户目录的递归
;; 扫描，unbound variable 永不报错，进程无限挂起。本测试确保：
;;  - tests / build / node_modules 等不可能定义库的目录不参与扫描；
;;  - 向上相对路径串联的 load-path 下，CLI 仍立即报错退出（不挂起）。
(import (liii check)
  (liii either)
  (liii os)
  (liii path)
  (liii string)
  (liii subprocess)
  (liii sys)
) ;import

(check-set-mode! 'report-failed)

;; 不参与扫描的目录名：版本库、构建产物、依赖缓存与测试目录。

(define library-hint-skipped-dirs '("tests" "build" "node_modules"))

(define (library-hint-cleanup base)
  (define (drop-file path)
    (when (path-file? path)
      (delete-file (path->string path))
    ) ;when
  ) ;define
  (define (drop-dir path)
    (when (path-dir? path)
      (path-rmdir (path->string path))
    ) ;when
  ) ;define
  (for-each (lambda (file)
              (drop-file (path-join base "libroot" "bad" file))
              (drop-file (path-join base "libroot" "good" file))
            ) ;lambda
    '("broken.scm" "raw.scm" "deep.scm" "odd.scm" "quoted.scm" "unbalanced.scm")
  ) ;for-each
  (for-each (lambda (dir)
              (drop-file (path-join base "libroot" dir "hidden.scm"))
              (drop-dir (path-join base "libroot" dir))
            ) ;lambda
    library-hint-skipped-dirs
  ) ;for-each
  (drop-file (path-join base "hint-script.scm"))
  (drop-file (path-join base "upward-script.scm"))
  (drop-dir (path-join base "libroot" "bad"))
  (drop-dir (path-join base "libroot" "good"))
  (drop-dir (path-join base "libroot"))
  (drop-dir base)
) ;define

(define (library-hint-run-script script-path)
  (run-either (list (executable) "-m" "r7rs" (path->string script-path))
    :stdout  'capture
    :stderr  'stdout
    :timeout 120
  ) ;run-either
) ;define

;; levels = 0 -> "."，1 -> ".."，2 -> "../.."，以此类推

(define (library-hint-upward-entry levels)
  (if (= levels 0)
    "."
    (let loop
      ((n 1) (acc ".."))
      (if (>= n levels) acc (loop (+ n 1) (string-append acc "/..")))
    ) ;let
  ) ;if
) ;define

;; 生成 (list "." ".." "../.." ...) 的字面量文本：层数足够深时必然触达卷根，
;; 旧实现会把它展开成整盘递归扫描（issue #1827 的挂起现场）。

(define (library-hint-upward-load-path-text levels)
  (let loop
    ((n 0) (acc ""))
    (if (> n levels)
      acc
      (loop (+ n 1)
        (string-append acc
          (if (string-null? acc) "" " ")
          "\""
          (library-hint-upward-entry n)
          "\""
        ) ;string-append
      ) ;loop
    ) ;if
  ) ;let
) ;define

(let* ((base
         (path-join (path-temp-dir)
           (string-append "gf-library-hint-" (number->string (getpid)))
         ) ;path-join
       ) ;base
       (libroot (path-join base "libroot"))
       (bad-dir (path-join libroot "bad"))
       (good-dir (path-join libroot "good"))
       (script-path (path-join base "hint-script.scm"))
       (upward-script-path (path-join base "upward-script.scm"))
      ) ;
  (library-hint-cleanup base)
  (mkdir (path->string base))
  (mkdir (path->string libroot))
  (mkdir (path->string bad-dir))
  (mkdir (path->string good-dir))
  (for-each
    (lambda (dir)
      (mkdir (path->string (path-join libroot dir)))
      (path-write-text (path-join libroot dir "hidden.scm")
        (string-append "(define-library (fixture hidden-" dir ")\n"
          "  (export hidden-in-" dir ")\n" "  (begin)\n" ")\n"
        ) ;string-append
      ) ;path-write-text
    ) ;lambda
    library-hint-skipped-dirs
  ) ;for-each
  (path-write-text (path-join bad-dir "broken.scm")
    "(define-library (fixture broken)\n  (export nothing-here)\n  (begin\n    (define value \"unterminated\n  )\n)\n"
  ) ;path-write-text
  (path-write-text (path-join bad-dir "raw.scm")
    "(define-library (fixture raw)\n  (export raw-only)\n  (begin\n    (define value (&-#\"\"\n      (char=? #\\a #\\()\n      \"\"))\n  )\n)\n"
  ) ;path-write-text
  (path-write-text (path-join bad-dir "unbalanced.scm")
    "(define-library (fixture unbalanced)\n  (export broken-only)\n  (begin)\n"
  ) ;path-write-text
  (path-write-text (path-join bad-dir "deep.scm")
    (string-append "(define-library (fixture deep)\n  (export deep-only)\n  (begin\n    (define value '"
      (make-string 400 #\()
      (make-string 400 #\))
      ")\n  )\n)\n"
    ) ;string-append
  ) ;path-write-text
  (path-write-text (path-join good-dir "odd.scm")
    (string-append "#| block comment with ( parens ) and ; semicolon |#\n"
      "(define-library (fixture odd)\n" "  (import (scheme base))\n"
      "  #;(export not-this)\n"
      "  (export (rename hidden hinted-fn) plain-fn)\n" "  (begin\n"
      "    (define hidden 1)\n" "    (define plain-fn 2)\n"
      "    (define text \"string with ( parens ) and ; semicolon\")\n"
      "    (define open-char #\\()\n" "  )\n" ")\n"
    ) ;string-append
  ) ;path-write-text
  (path-write-text (path-join good-dir "quoted.scm")
    "'(define-library (fixture quoted) (export quoted-only))\n"
  ) ;path-write-text
  (path-write-text script-path
    (string-append "(import (scheme base))\n"
      "(set! *load-path* (append (list "
      (object->string (path-as-posix libroot))
      ") *load-path*))\n"
      "(display (hinted-fn 1))\n"
    ) ;string-append
  ) ;path-write-text
  (path-write-text upward-script-path
    (string-append "(import (scheme base))\n"
      "(set! *load-path*\n"
      "  (append (list "
      (library-hint-upward-load-path-text 12)
      ")\n"
      "    *load-path*))\n"
      "(display \"A\\n\")\n"
      "(flush-output-port (current-output-port))\n"
      "(nonexistent-xyz-fn)\n"
      "(display \"B\\n\")\n"
    ) ;string-append
  ) ;path-write-text

  (dynamic-wind (lambda () #f)
    (lambda ()
      (let ((old-load-path *load-path*))
        (set! *load-path* (list (path->string libroot)))
        (check (g_function-libraries "hinted-fn") => '((fixture odd)))
        (check (g_function-libraries "plain-fn") => '((fixture odd)))
        (check (g_function-libraries "not-this") => '())
        (check (g_function-libraries "quoted-only") => '())
        (check (g_function-libraries "nothing-here") => '())
        (check (g_function-libraries "raw-only") => '((fixture raw)))
        ;; 不定义可导入库的目录（测试/构建产物/依赖缓存）不参与扫描
        (for-each
          (lambda (dir)
            (check (g_function-libraries (string-append "hidden-in-" dir)) => '())
          ) ;lambda
          library-hint-skipped-dirs
        ) ;for-each
        (set! *load-path* old-load-path)
      ) ;let
      ;; CLI：错误打印时的提示扫描必须跳过坏文件并给出提示
      (let ((result (library-hint-run-script script-path)))
        (check (either-left? result) => #t)
        (let* ((process-error (to-left result))
               (code (process-error-code process-error))
               (output (process-error-stdout process-error))
              ) ;
          (check (number? code) => #t)
          (check-true (string-contains? output "unbound variable hinted-fn"))
          (check-true (string-contains? output "Hint:"))
          (check-true (string-contains? output "(fixture odd)"))
        ) ;let*
      ) ;let
      ;; issue #1827：*load-path* 含多条向上相对路径时，unbound variable 必须
      ;; 立即报错退出，而不是退化成整盘扫描后无限挂起。
      (let ((result (library-hint-run-script upward-script-path)))
        (check (either-left? result) => #t)
        (let* ((process-error (to-left result))
               (code (process-error-code process-error))
               (output (process-error-stdout process-error))
              ) ;
          (check (number? code) => #t)
          (check-true (string-contains? output "A"))
          (check-true (string-contains? output "unbound variable nonexistent-xyz-fn"))
          (check-false (string-contains? output "Command timed out"))
        ) ;let*
      ) ;let
    ) ;lambda
    (lambda () (library-hint-cleanup base))
  ) ;dynamic-wind
) ;let*

(check-report)
